#include "emission/gad_emit.hpp"

#include <algorithm>
#include <unordered_map>
#include <utility>

#include "api/infer.hpp"
#include "emission/symbol.hpp"
#include "gad.hpp"
#include "paths.hpp"

namespace xport {

namespace {

gad::Decider to_gad(RepresentationSource source) {
    switch (source) {
    case RepresentationSource::Inline:
        return gad::Decider::Inline;
    case RepresentationSource::Config:
        return gad::Decider::Config;
    case RepresentationSource::Inferred:
        return gad::Decider::Inferred;
    }

    std::unreachable();
}

const char *representation_reason(RepresentationSource source, const char *inferred,
                  const char *annotated, const char *configured) {
    switch (source) {
    case RepresentationSource::Inferred:
        return inferred;
    case RepresentationSource::Inline:
        return annotated;
    case RepresentationSource::Config:
        return configured;
    }

    std::unreachable();
}

gad::Constraint to_gad(const Constraint &constraint) {
    switch (constraint.kind) {
    case ConstraintKind::Min:
        return {gad::Constraint::Min{constraint.values[0]}};
    case ConstraintKind::Max:
        return {gad::Constraint::Max{constraint.values[0]}};
    case ConstraintKind::OneOf:
        return {gad::Constraint::OneOf{constraint.values}};
    case ConstraintKind::NonEmpty:
        return {gad::Constraint::NonEmpty{}};
    case ConstraintKind::Length:
        return {gad::Constraint::Length{constraint.values[0], constraint.values[1]}};
    case ConstraintKind::Finite:
        return {gad::Constraint::Finite{}};
    case ConstraintKind::NonNull:
        return {gad::Constraint::NonNull{}};
    }

    std::unreachable();
}

gad::Dtype to_gad(Dtype d) {
    switch (d) {
    case Dtype::Bool:
        return gad::Dtype::Bool;
    case Dtype::I8:
        return gad::Dtype::I8;
    case Dtype::I16:
        return gad::Dtype::I16;
    case Dtype::I32:
        return gad::Dtype::I32;
    case Dtype::I64:
        return gad::Dtype::I64;
    case Dtype::U8:
        return gad::Dtype::U8;
    case Dtype::U16:
        return gad::Dtype::U16;
    case Dtype::U32:
        return gad::Dtype::U32;
    case Dtype::U64:
        return gad::Dtype::U64;
    case Dtype::F32:
        return gad::Dtype::F32;
    case Dtype::F64:
        return gad::Dtype::F64;
    }

    std::unreachable();
}

gad::Access to_gad(const Access &a) {
    gad::Parent parent{gad::Parent::Unknown{}};
    switch (a.parent) {
    case ParentKind::Self:
        parent = gad::Parent{gad::Parent::Self{}};
        break;
    case ParentKind::Param:
        parent = gad::Parent{gad::Parent::Param{a.parent_param}};
        break;
    case ParentKind::Static:
        parent = gad::Parent{gad::Parent::Static{}};
        break;
    case ParentKind::Unknown:
        break;
    }

    gad::Ownership own{gad::Ownership::Owned{}};
    switch (a.own) {
    case Own::Owned:
        break;
    case Own::Borrowed:
        own = gad::Ownership{gad::Ownership::Borrowed{parent}};
        break;
    case Own::Shared:
        own = gad::Ownership{gad::Ownership::Shared{}};
        break;
    case Own::Weak:
        own = gad::Ownership{gad::Ownership::Weak{}};
        break;
    }

    return gad::Access{own, a.writable, a.nullable};
}

gad::Direction to_gad(Dir d) {
    return d == Dir::In    ? gad::Direction::In
           : d == Dir::Out ? gad::Direction::Out
                   : gad::Direction::InOut;
}

std::string location(const Options &options, const Location &where) {
    const auto relative = relative_to_roots(where.file, options.include_roots);
    return relative.value_or(where.file) + ":" + std::to_string(where.line);
}

} // namespace

std::expected<std::string, std::string> build_gad_cbor(const Plan &plan) {
    const Options &options = *plan.options;
    const Extraction &m = plan.model();
    gad::Builder b;
    auto [api, api_ticket] = b.declare_api();

    // Declare every node first: types, classes and functions refer to each other.
    std::vector<gdecl::Ref<gad::Type>> type_refs;
    std::vector<gdecl::Ticket<gad::Type>> type_tickets;
    for (size_t i = 0; i < plan.types.size(); i++) {
        auto [ref, ticket] = b.declare_type();
        type_refs.push_back(ref);
        type_tickets.push_back(std::move(ticket));
    }

    std::vector<gdecl::Ref<gad::Enum>> enum_refs;
    std::vector<gdecl::Ticket<gad::Enum>> enum_tickets;
    for (size_t i = 0; i < m.enums.size(); i++) {
        auto [ref, ticket] = b.declare_enum();
        enum_refs.push_back(ref);
        enum_tickets.push_back(std::move(ticket));
    }

    std::vector<gdecl::Ref<gad::Struct>> struct_refs;
    std::vector<gdecl::Ticket<gad::Struct>> struct_tickets;
    for (size_t i = 0; i < m.structs.size(); i++) {
        auto [ref, ticket] = b.declare_struct();
        struct_refs.push_back(ref);
        struct_tickets.push_back(std::move(ticket));
    }

    std::vector<gdecl::Ref<gad::Class>> class_refs;
    std::vector<gdecl::Ticket<gad::Class>> class_tickets;
    std::vector<gdecl::Ref<gad::Function>> release_refs;
    std::vector<gdecl::Ticket<gad::Function>> release_tickets;
    for (size_t i = 0; i < m.classes.size(); i++) {
        auto [ref, ticket] = b.declare_class();
        class_refs.push_back(ref);
        class_tickets.push_back(std::move(ticket));
        auto [release, release_ticket] = b.declare_function();
        release_refs.push_back(release);
        release_tickets.push_back(std::move(release_ticket));
    }

    std::vector<gdecl::Ref<gad::Function>> function_refs;
    std::vector<gdecl::Ticket<gad::Function>> function_tickets;
    for (size_t i = 0; i < m.functions.size(); i++) {
        auto [ref, ticket] = b.declare_function();
        function_refs.push_back(ref);
        function_tickets.push_back(std::move(ticket));
    }

    auto type_ref = [&](int model_type) {
        return type_refs[static_cast<size_t>(plan.gad_of[static_cast<size_t>(model_type)])];
    };
    auto handle_type_of_class = [&](size_t class_index) {
        return type_refs[static_cast<size_t>(plan.class_gad_type[class_index])];
    };

    for (size_t i = 0; i < plan.types.size(); i++) {
        const GadType &t = plan.types[i];
        gad::TypeKind kind{gad::TypeKind::Unit{}};
        auto ref_of = [&](int id) { return type_refs[static_cast<size_t>(id)]; };
        switch (t.kind) {
        case Kind::Unit:
            break;
        case Kind::Scalar:
            kind = gad::TypeKind{gad::TypeKind::Scalar{to_gad(t.dtype)}};
            break;
        case Kind::String:
            kind = gad::TypeKind{gad::TypeKind::String{}};
            break;
        case Kind::Enum:
            kind = gad::TypeKind{
                gad::TypeKind::Enum{enum_refs[static_cast<size_t>(t.decl)]}};
            break;
        case Kind::Struct:
            kind = gad::TypeKind{
                gad::TypeKind::Struct{struct_refs[static_cast<size_t>(t.decl)]}};
            break;
        case Kind::Class:
            kind = gad::TypeKind{
                gad::TypeKind::Handle{class_refs[static_cast<size_t>(t.decl)]}};
            break;
        case Kind::Optional:
            kind = gad::TypeKind{gad::TypeKind::Optional{ref_of(t.args[0])}};
            break;
        case Kind::Pointer: {
            const Indirection &ind = t.indirection;
            gad::Extent extent{gad::Extent::One{}};
            switch (ind.extent) {
            case ExtentKind::One:
                break;
            case ExtentKind::Count:
                extent = gad::Extent{
                    gad::Extent::Count{static_cast<int64_t>(ind.count)}};
                break;
            case ExtentKind::FromParam:
                extent = gad::Extent{
                    gad::Extent::FromParam{ind.param + ind.has_receiver}};
                break;
            case ExtentKind::NulTerminated:
                extent = gad::Extent{gad::Extent::NulTerminated{}};
                break;
            }

            const gad::Lifetime lifetime =
                ind.lifetime == Lifetime::Call     ? gad::Lifetime::Call
                : ind.lifetime == Lifetime::Object ? gad::Lifetime::Object
                                   : gad::Lifetime::Program;
            kind = gad::TypeKind{gad::TypeKind::Pointer{
                ref_of(t.args[0]),
                gad::Indirection{extent, ind.nullable, ind.writable, lifetime,
                         ind.aliasing == Aliasing::Unique
                         ? gad::Aliasing::Unique
                         : gad::Aliasing::Identity,
                         gad::Fact{to_gad(ind.decided_by), ind.why}}}};
            break;
        }
        case Kind::Array:
            kind = gad::TypeKind{gad::TypeKind::Array{
                ref_of(t.args[0]),
                t.extent ? std::optional<int64_t>(static_cast<int64_t>(*t.extent))
                     : std::nullopt}};
            break;
        case Kind::Accessor:
            kind = gad::TypeKind{gad::TypeKind::Accessor{ref_of(t.args[0])}};
            break;
        case Kind::Callback: {
            std::vector<gdecl::Ref<gad::Type>> params;
            for (size_t i = 1; i < t.args.size(); i++) {
                params.push_back(ref_of(t.args[i]));
            }

            kind = gad::TypeKind{
                gad::TypeKind::Callback{ref_of(t.args[0]), std::move(params)}};
            break;
        }
        case Kind::Variant:
        case Kind::Tuple: {
            std::vector<gdecl::Ref<gad::Type>> elements;
            for (int arg : t.args) {
                elements.push_back(ref_of(arg));
            }

            kind = t.kind == Kind::Variant
                   ? gad::TypeKind{gad::TypeKind::Variant{std::move(elements)}}
                   : gad::TypeKind{gad::TypeKind::Tuple{std::move(elements)}};
            break;
        }
        }

        b.define_type(std::move(type_tickets[i]),
                  gad::Type{std::move(kind), t.display, t.c_name});
    }

    auto origin = [&](const std::string &reason, const std::string &source,
              const Location &where, gad::Decider decider = gad::Decider::Inferred) {
        return gad::Origin{decider, reason, source, location(options, where), where.doc};
    };

    auto named_origin = [&](std::string reason, const std::string &source,
                const Location &where, RepresentationSource by,
                const ExportName &name) {
        if (!name.name.empty()) {
            reason += ", rename=" + name.name;
        }

        return origin(reason, source, where, to_gad(std::max(by, name.by)));
    };
    for (size_t i = 0; i < m.enums.size(); i++) {
        const EnumDecl &e = m.enums[i];
        std::vector<gad::Enumerator> enumerators;
        for (const auto &[name, value] : e.enumerators) {
            enumerators.push_back({name, value});
        }

        b.define_enum(
            std::move(enum_tickets[i]),
            gad::Enum{e.name, e.scope, std::move(enumerators),
                  named_origin("an enum used by the API", e.cxx.substr(2), e.where,
                       RepresentationSource::Inferred, e.exported_as)});
    }

    for (size_t i = 0; i < m.structs.size(); i++) {
        const StructDecl &s = m.structs[i];
        std::vector<gad::Field> fields;
        for (const Field &f : s.fields) {
            fields.push_back({f.name, type_ref(f.type)});
        }

        const std::string name = s.cxx.substr(2);
        b.define_struct(
            std::move(struct_tickets[i]),
            gad::Struct{
            s.name, s.scope, std::move(fields),
            named_origin(representation_reason(s.representation_source,
                               "an aggregate with only public "
                               "value-type fields: passed by value",
                               "annotated as a value aggregate",
                               "configured as a value aggregate"),
                     name, s.where, s.representation_source, s.exported_as)});
    }

    auto use_of = [&](const TypeUse &use) {
        std::optional<gad::Layout> layout;
        if (use.layout != Layout::Default) {
            layout = use.layout == Layout::Copy ? gad::Layout::Copy : gad::Layout::View;
        }

        std::vector<gad::ConstraintFact> constraints;
        for (const Constraint &c : use.constraints) {
            constraints.push_back({to_gad(c), {to_gad(c.by), c.reason}});
        }

        std::optional<gad::Invocation> invocation;
        if (use.invocation) {
            const auto context = use.invocation->context == Invocation::CallingThread
                         ? gad::InvocationContext::CallingThread
                         : gad::InvocationContext::AnyThread;
            invocation =
                gad::Invocation{context, gad::Fact{to_gad(use.invocation->decided_by),
                                   use.invocation->reason}};
        }

        return gad::TypeUse{type_ref(use.type),
                    to_gad(use.access),
                    gad::Fact{to_gad(use.decided_by), use.why},
                    layout,
                    std::move(constraints),
                    std::move(invocation)};
    };
    for (size_t i = 0; i < m.functions.size(); i++) {
        const Function &f = m.functions[i];
        std::vector<gad::Param> params;
        gad::FunctionKind kind{gad::FunctionKind::Free{}};
        std::string reason = "a free function";
        if (f.owner >= 0) {
            const size_t owner = static_cast<size_t>(f.owner);
            const gdecl::Ref<gad::Class> cls = class_refs[owner];
            const std::string name = m.classes[owner].qualified_name();
            switch (f.kind) {
            case FunctionKind::Ctor:
                kind = gad::FunctionKind{gad::FunctionKind::Ctor{cls}};
                reason = f.override_constructor
                         ? "a constructor with virtual overrides of " + name
                         : "a public constructor of " + name;
                break;
            case FunctionKind::Method:
                kind = gad::FunctionKind{gad::FunctionKind::Method{cls}};
                reason = "a public method of " + name;
                break;
            case FunctionKind::Getter:
                kind = gad::FunctionKind{gad::FunctionKind::Getter{cls}};
                reason = "a public field of " + name + ", read through a getter";
                break;
            case FunctionKind::Setter:
                kind = gad::FunctionKind{gad::FunctionKind::Setter{cls}};
                reason = "a public non-const field of " + name +
                     ", written through a setter";
                break;
            case FunctionKind::Free:
                break;
            }

            if (f.kind != FunctionKind::Ctor) {
                const Receiver receiver = receiver_of(f);
                params.push_back(
                    {"self",
                     gad::TypeUse{handle_type_of_class(owner),
                          to_gad(receiver.access),
                          gad::Fact{gad::Decider::Inferred, receiver.why},
                          std::nullopt,
                          {},
                          std::nullopt},
                     gad::Direction::In});
            }
        } else if (f.scope.size() > 0 && f.kind == FunctionKind::Free) {
            reason = "a free function";
        }

        const bool has_receiver = !params.empty();
        for (const Parameter &p : f.params) {
            std::string name = p.name;
            if (has_receiver && name == "self") {
                name = "self_arg";
                while (std::ranges::contains(f.params, name, &Parameter::name)) {
                    name += "_";
                }
            }

            params.push_back({std::move(name), use_of(p.use), to_gad(p.dir)});
        }

        std::vector<std::string> throws;
        for (const Thrown &t : f.throws) {
            throws.push_back(t.name);
        }

        if (f.noexcept_declared) {
            reason += ", declared non-throwing";
        }

        gad::Decider decider = to_gad(f.directive_source);
        if (!f.directive_reason.empty()) {
            reason += ", " + f.directive_reason;
        }

        if (const auto &conversion = plan.conversions[i]) {
            const auto cls = class_refs[conversion->owner];
            decider = gad::Decider::Config;
            if (conversion->kind == Plan::ConversionKind::Reconstruct) {
                kind = gad::FunctionKind{gad::FunctionKind::FromValue{cls}};
                reason += ", configured to reconstruct " +
                      m.classes[conversion->owner].qualified_name() +
                      " from its value";
            } else {
                kind =
                    f.kind == FunctionKind::Method
                    ? gad::FunctionKind{gad::FunctionKind::ToValueMethod{cls}}
                    : gad::FunctionKind{gad::FunctionKind::ToValue{cls}};
                reason += ", configured to extract a detached value";
            }
        }

        b.define_function(
            std::move(function_tickets[i]),
            gad::Function{f.name, f.scope, plan.symbols[i], std::move(kind),
                  std::move(params), use_of(f.ret), std::move(throws),
                  origin(reason,
                     !f.native_qualified_name.empty() ? f.native_qualified_name
                     : f.native_name.empty()	  ? f.qualified_name()
                                      : f.native_name,
                     f.where, decider)});
    }

    std::unordered_map<size_t, std::vector<gdecl::Ref<gad::Function>>> ctors, methods,
        accessors;
    for (size_t i = 0; i < m.functions.size(); i++) {
        const Function &f = m.functions[i];
        if (f.owner < 0) {
            continue;
        }

        auto &target = f.kind == FunctionKind::Ctor	? ctors
                   : f.kind == FunctionKind::Method ? methods
                                : accessors;
        target[static_cast<size_t>(f.owner)].push_back(function_refs[i]);
    }

    for (size_t c = 0; c < m.classes.size(); c++) {
        const ClassDecl &cls = m.classes[c];
        const std::string name = cls.qualified_name();
        std::vector<std::string> scope = cls.scope;
        scope.push_back(cls.name);
        const gad::Access self_access =
            to_gad(Access{Own::Borrowed, ParentKind::Unknown, 0, true, false});
        const gad::Fact fact{gad::Decider::Inferred,
                     "the receiver: borrowed for the call, never null"};
        b.define_function(
            std::move(release_tickets[c]),
            gad::Function{"release",
                  scope,
                  plan.release_symbols[c],
                  gad::FunctionKind{gad::FunctionKind::Dtor{class_refs[c]}},
                  {gad::Param{"self",
                          gad::TypeUse{handle_type_of_class(c),
                               self_access,
                               fact,
                               std::nullopt,
                               {},
                               std::nullopt},
                          gad::Direction::In}},
                  gad::TypeUse{type_refs[static_cast<size_t>(plan.unit_gad)],
                           to_gad(Access{}),
                           gad::Fact{gad::Decider::Inferred, "no result"},
                           std::nullopt,
                           {},
                           std::nullopt},
                  {},
                  origin("frees the handle, and the object if the handle owns it",
                     cls.qualified_name() + "::release", cls.where)});
        std::vector<gdecl::Ref<gad::Class>> bases;
        for (int base : cls.bases) {
            bases.push_back(class_refs[static_cast<size_t>(base)]);
        }

        std::vector<gdecl::Ref<gad::Class>> upcasts;
        for (int base : cls.upcasts) {
            upcasts.push_back(class_refs[static_cast<size_t>(base)]);
        }

        b.define_class(
            std::move(class_tickets[c]),
            gad::Class{
            cls.name, cls.scope, plan.type_symbols[c], cls.copyable, std::move(bases),
            std::move(upcasts), std::move(ctors[c]), release_refs[c],
            std::move(methods[c]), std::move(accessors[c]),
            named_origin(representation_reason(cls.representation_source,
                               cls.copyable
                                   ? "a class: handles, copyable"
                                   : "a class: handles, not copyable",
                               "annotated as an identity type",
                               "configured as an identity type"),
                     cls.exported_as.name.empty() && name == cls.cxx.substr(2)
                     ? name
                     : cls.cxx.substr(2),
                     cls.where, cls.representation_source, cls.exported_as)});
    }

    std::vector<gdecl::Ref<gad::Enum>> enums = enum_refs;
    std::vector<gdecl::Ref<gad::Struct>> structs = struct_refs;
    std::vector<gdecl::Ref<gad::Function>> free_functions;
    for (size_t i = 0; i < m.functions.size(); i++) {
        if (m.functions[i].owner < 0) {
            free_functions.push_back(function_refs[i]);
        }
    }

    b.define_api(std::move(api_ticket),
             gad::Api{options.library, shim_header_name(options.library), type_refs,
                  std::move(enums), std::move(structs), class_refs,
                  std::move(free_functions)});

    auto cbor = b.finish_cbor(api);
    if (!cbor) {
        std::string msg = "building the GAD failed:";
        for (const gdecl::Problem &p : cbor.error()) {
            msg += "\n  " + gdecl::to_string(p);
        }

        return std::unexpected(std::move(msg));
    }

    return *cbor;
}

} // namespace xport
