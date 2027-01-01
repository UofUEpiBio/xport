module XportRuntime

import Libdl

abstract type XportError <: Exception end

const ERROR_KINDS = Dict{String,DataType}()

for (type, kind) in (
    (:ProviderException, "exception"),
    (:InvalidArgument, "invalid_argument"),
    (:NullDereference, "null_deref"),
    (:WrongType, "wrong_type"),
    (:Unsupported, "unsupported"),
    (:ConstraintViolation, "constraint"),
    (:ResultConstraintViolation, "result_constraint"),
    (:GenericError, "error"),
)
    @eval begin
        struct $type <: XportError
            message::String
            type_name::String
        end

        ERROR_KINDS[$kind] = $type
    end
end

Base.showerror(io::IO, error::XportError) = print(io, error.message)

make_error(kind::String, message::String, type_name::String) =
    get(ERROR_KINDS, kind, GenericError)(message, type_name)

error_message(error) = sprint(showerror, error)

invalid_argument(text) = throw(InvalidArgument(text, ""))

# A provider pointer, kept alive with whatever it borrows from. The C shim reads the first four fields in place,
# so their order and types are part of the contract.
mutable struct Handle
    ptr::Ptr{Cvoid}
    type::Ptr{Cvoid}
    finalizer::Ptr{Cvoid}
    read_only::Bool
    parent::Any

    function Handle(type::Ptr{Cvoid}, finalizer_pointer::Ptr{Cvoid}, parent)
        handle = new(C_NULL, type, finalizer_pointer, false, parent)
        finalizer_pointer == C_NULL || finalizer(finalize_handle, handle)
        return handle
    end
end

function finalize_handle(handle::Handle)
    handle.finalizer == C_NULL || ccall(handle.finalizer, Cvoid, (Any,), handle)
    return nothing
end

new_handle(type::Ptr{Cvoid}, finalizer_pointer::Ptr{Cvoid}, parent) =
    Handle(type, finalizer_pointer, parent)

abstract type Object end

unwrap(object::Object) = getfield(object, :ptr)
unwrap(value) = value
wrap_handle(::Type{T}, handle) where {T} = handle === nothing ? nothing : T(handle)
# What `object.method` evaluates to. One type serves every method: a closure per method slows loading, as
# Julia lowers them all with the getproperty that holds them.
struct BoundMethod{F,S} <: Function
    f::F
    self::S
end

(method::BoundMethod)(args...; kwargs...) = method.f(method.self, args...; kwargs...)

Base.show(io::IO, method::BoundMethod) = print(io, "method of ", nameof(typeof(method.self)))
Base.show(io::IO, ::MIME"text/plain", method::BoundMethod) = show(io, method)

no_member(class, name) = throw(ErrorException(string(class, " has no member ", name)))

const ARENAS = Any[]
const ARENA_LOCK = ReentrantLock()

function register_arena(arena)
    lock(ARENA_LOCK) do
        push!(ARENAS, arena)
    end

    return nothing
end

const PRESERVED = Dict{Int64,Any}()
const PRESERVED_LOCK = ReentrantLock()
const PRESERVED_NEXT = Ref{Int64}(0)

function preserve(value)
    return lock(PRESERVED_LOCK) do
        key = (PRESERVED_NEXT[] += 1)
        PRESERVED[key] = value
        return key
    end
end

function unpreserve(key::Int64)
    lock(PRESERVED_LOCK) do
        delete!(PRESERVED, key)
    end

    return nothing
end

is_callable(value) = value isa Function || value isa Type || !isempty(methods(value))

make_record(names::Vector{Symbol}, values::Vector{Any}) = NamedTuple{Tuple(names)}(Tuple(values))
make_tuple(values::Vector{Any}) = Tuple(values)
matrix_rows(matrix::AbstractMatrix) = [collect(matrix[i, :]) for i in axes(matrix, 1)]

function rows_matrix(rows::AbstractVector)
    isempty(rows) && return rows
    columns = length(first(rows))
    (columns == 0 || any(row -> length(row) != columns, rows)) && return rows
    return permutedims(reduce(hcat, rows))
end

as_array(value) = value isa AbstractArray && !(value isa Array) ? collect(value) : value

with_field(record::NamedTuple, key::Symbol, value) = merge(record, NamedTuple{(key,)}((value,)))

map_member(value, mapper) = mapper isa Function ? mapper(value) : value
map_optional(value, mapper) = value === nothing ? nothing : mapper(value)

map_members(value::NamedTuple, mappers) =
    NamedTuple{keys(value)}(ntuple(i -> map_member(value[i], get(mappers, keys(value)[i], nothing)), length(value)))

map_members(value::Tuple, mappers::Tuple) = ntuple(i -> map_member(value[i], mappers[i]), length(value))
map_members(value, mappers) = value

function map_variant(value, mappers)
    value isa NamedTuple && keys(value) == (:index, :value) || return value
    index = value.index
    (index isa Integer && 1 <= index <= length(mappers) && mappers[index] isa Function) || return value
    return (index = index, value = mappers[index](value.value))
end

function wrap_callback(callback, map_arguments, map_result)
    is_callable(callback) || return callback
    return function (arguments...)
        mapped = map_arguments === nothing ? arguments : map_arguments(arguments)
        result = callback(mapped...)
        return map_result === nothing ? result : map_result(result)
    end
end

@generated function invoke_native(pointer::Ptr{Cvoid}, handle, arguments::Vararg{Any,N}) where {N}
    types = Expr(:tuple, (:Any for _ in 0:N)...)
    forwarded = [:(arguments[$i]) for i in 1:N]
    return :(ccall(pointer, Any, $types, handle, $(forwarded...)))
end

function make_callback(handle, routine::String, arity::Int, library::String; map_arguments = nothing, map_result = nothing)
    handle === nothing && return nothing
    pointer = Libdl.dlsym(Libdl.dlopen(library), routine)
    return function (arguments...)
        length(arguments) == arity || invalid_argument("incorrect callback arity")
        mapped = map_arguments === nothing ? arguments : map_arguments(arguments)
        result = invoke_native(pointer, handle, mapped...)
        return map_result === nothing ? result : map_result(result)
    end
end

function override_table(given, methods::Vector{String})
    table = Dict{String,Any}()
    if given !== nothing
        for (key, value) in pairs(given)
            name = String(key)
            name in methods || invalid_argument("overrides must be a named collection of virtual methods")
            table[name] = value
        end
    end

    return [Symbol(".override.", method) => get(table, method, nothing) for method in methods]
end

struct Candidate
    formals::Vector{String}
    scorers::Vector{Any}
    receiver::Int
end

make_candidate(formals, scorers, receiver) = Candidate(formals, scorers, receiver)

const TABLES = Dict{String,Vector{Candidate}}()
overload_table(id::String, build) = get!(build, TABLES, id)

function collect_arguments(positional, keywords)
    values = Any[positional...]
    names = fill("", length(values))
    for (key, value) in keywords
        push!(values, value)
        push!(names, String(key))
    end

    return (values, all(isempty, names) ? nothing : names)
end

# For each formal, the index of the supplied argument that fills it, or nothing when the names do not fit.
function arrange(supplied::Vector{String}, formals::Vector)
    count = length(formals)
    positions = zeros(Int, count)
    for (i, name) in pairs(supplied)
        isempty(name) && continue
        position = findfirst(==(name), formals)
        (position === nothing || position in positions) && return nothing
        positions[i] = position
    end

    free = [position for position in 1:count if !(position in positions)]
    next = 1
    for i in 1:count
        if positions[i] == 0
            positions[i] = free[next]
            next += 1
        end
    end

    order = zeros(Int, count)
    for (i, position) in pairs(positions)
        order[position] = i
    end

    return order
end

shown_type(value) =
    value isa Function ? "Function" : value isa Object ? string(nameof(typeof(value))) : string(typeof(value))

# The callbacks of an override constructor are the generator's own formals, not the caller's.
is_override(name) = startswith(name, ".override.")

function no_match(label, formals, positional, keywords = ())
    hidden = isempty(formals) ? 0 : count(is_override, first(formals))
    isempty(keywords) && (positional = positional[1:max(0, length(positional) - hidden)])
    given = String[shown_type(value) for value in positional]
    for (name, value) in keywords
        is_override(String(name)) || push!(given, string(name, " = ", shown_type(value)))
    end

    expected = unique(string("(", join(filter(!is_override, each), ", "), ")") for each in formals)
    invalid_argument(
        string(label, "(): no matching overload for (", join(given, ", "), "); expected ", join(expected, " or ")),
    )
end

# Keywords take no part in dispatch: put them in position, then let dispatch choose. A call no typed method
# takes goes on to the catch-all, which holds whatever needs scoring.
function by_name(f, label, formals, prefix, positional, keywords)
    values, supplied = collect_arguments(positional, keywords)
    fallback = nothing
    for each in formals
        length(each) == length(values) || continue
        order = arrange(supplied, each)
        order === nothing && continue
        arguments = (prefix..., values[order]...)
        types = Tuple{map(Core.Typeof, arguments)...}
        hasmethod(f, types) && !which(f, types).isva && return f(arguments...)
        fallback === nothing && (fallback = arguments)
    end

    fallback === nothing && no_match(label, formals, positional, keywords)
    return f(fallback...)
end

function score_cost(scorers, values)
    total = 0.0
    for (scorer, value) in zip(scorers, values)
        each = Float64(scorer(value))
        isinf(each) && return Inf
        total += each
    end

    return total
end

function dispatch_overload(label, values, formals, candidates, invoke, receiver = nothing)
    read_only = receiver isa Handle && receiver.read_only
    scores = fill(Inf, length(candidates))
    twins = falses(length(candidates))
    for (i, each) in pairs(candidates)
        length(each.formals) == length(values) || continue
        read_only && each.receiver == 1 && continue
        scores[i] = score_cost(each.scorers, values)
        twins[i] = each.receiver == -1
    end

    best = findall(i -> isfinite(scores[i]) && scores[i] == minimum(scores), eachindex(scores))
    read_only || (best = filter(i -> !twins[i], best))
    isempty(best) && no_match(label, formals, values)
    length(best) == 1 || invalid_argument(string(label, "(): ambiguous overload"))

    chosen = best[1]
    return invoke(chosen)(values...)
end

end
