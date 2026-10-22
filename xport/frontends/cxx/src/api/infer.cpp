#include "api/infer.hpp"

#include "api/form.hpp"
#include "api/signature.hpp"

namespace xport {

namespace {

bool is_class(const Extraction &e, int type) {
    return e.types[static_cast<size_t>(type)].kind == Kind::Class;
}

bool is_member(const Function &f) {
    return f.kind == FunctionKind::Method || f.kind == FunctionKind::Getter ||
           f.kind == FunctionKind::Setter;
}

const char *form_phrase(Form form) {
    switch (form) {
    case Form::ConstLRef:
        return "const T&";
    case Form::LRef:
        return "T&";
    case Form::ConstPointer:
        return "const T*";
    case Form::Pointer:
        return "T*";
    default:
        return "T";
    }
}

std::expected<void, std::string> class_parameter(const Extraction &e, const Function &f,
                         Parameter &p, ConsumeResolver &consume,
                         const ConsumeDirectives &stated) {
    ConsumeSite site;
    static_cast<SignaturePosition &>(site) = parameter_position(f, p);
    site.function = f.kind;
    site.form = p.use.form;
    site.copyable =
        e.classes[static_cast<size_t>(e.types[static_cast<size_t>(p.use.type)].decl)].copyable;

    auto resolved = consume.resolve(site, stated);
    if (!resolved) {
        return std::unexpected(resolved.error());
    }

    p.use.access = {resolved->own, ParentKind::Unknown, 0, resolved->writable,
            resolved->nullable};

    const std::string null_text =
        resolved->nullable ? (!resolved->nullable_by.empty()
                      ? "nullable (" + resolved->nullable_by + ")"
                      : std::string("nullable (the conservative default)"))
                   : "never null";
    const bool pointer_like = p.use.form == Form::UniquePtr || p.use.form == Form::SharedPtr;
    switch (p.use.form) {
    case Form::Value:
        p.use.why = "class by value: copied into the call (the object moves out of "
                "the handle if the class cannot be copied)";
        break;
    case Form::ConstLRef:
        p.use.why = "const T&: borrowed for the call, never null, read-only";
        break;
    case Form::LRef:
        p.use.why = "T&: borrowed for the call, never null, may be modified";
        break;
    case Form::ConstPointer:
    case Form::Pointer:
        p.use.why = std::string(form_phrase(p.use.form)) + ": borrowed for the call, " +
                (p.use.form == Form::Pointer ? "may be modified, " : "read-only, ") +
                null_text;
        break;
    case Form::UniquePtr:
        p.use.why =
            "unique_ptr<T> parameter: ownership transfers to the provider; the handle "
            "is empty afterwards";
        break;
    case Form::SharedPtr:
        p.use.why = "shared_ptr<T> parameter: the provider shares the object";
        break;
    case Form::WeakPtr:
        p.use.why = "weak_ptr<T> parameter: the provider observes the object";
        break;
    }

    if (!resolved->nullable_by.empty()) {
        p.use.decided_by = RepresentationSource::Config;
        if (pointer_like) {
            p.use.why += "; " + null_text;
        } else {
            p.use.why += "; nullable from " + resolved->nullable_by;
        }
    }

    return {};
}

DirectionSite direction_site(const Function &f, const Parameter &p, DirectionKind kind) {
    DirectionSite site;
    static_cast<SignaturePosition &>(site) = parameter_position(f, p);

    site.function = f.kind;
    site.kind = kind;
    site.form = p.use.form;
    site.writable = p.use.access.writable;
    site.written_first = p.written_first;

    return site;
}

const contracts::FactSet &direction_stated(const StatedFacts &stated, const std::string &name) {
    static const contracts::FactSet none;
    const auto found = stated.directions.find(name);
    return found == stated.directions.end() ? none : found->second;
}

std::expected<void, std::string> value_parameter(const Extraction &e, const Function &f,
                         Parameter &p, InferContracts &contracts,
                         const StatedFacts &stated) {
    const Type &type = e.types[static_cast<size_t>(p.use.type)];
    Access &a = p.use.access;
    const FormTraits traits = traits_of(p.use.form);
    const bool indirect = traits.pointer || traits.reference;
    a = {indirect ? Own::Borrowed : Own::Owned, ParentKind::Unknown, 0,
         indirect && !traits.read_only, false};

    DirectionKind kind = DirectionKind::Value;
    bool const_elements = false;
    if (type.kind == Kind::Callback) {
        a = {Own::Owned, ParentKind::Unknown, 0, false, true};
        kind = DirectionKind::Callable;
    } else if (type.mutable_pointees) {
        a = {Own::Borrowed, ParentKind::Unknown, 0, true, false};
        kind = DirectionKind::Collection;
    } else if (type.container == "span") {
        a = {Own::Borrowed, ParentKind::Unknown, 0, !type.const_element, false};
        kind = DirectionKind::Span;
        const_elements = type.const_element;
    }

    DirectionSite site = direction_site(f, p, kind);
    site.const_elements = const_elements;
    site.output_slot = kind == DirectionKind::Value && p.use.form == Form::LRef &&
               !type.retained_pointees && !type.view && a.writable;
    auto direction = contracts.direction.resolve(site, direction_stated(stated, p.name));
    if (!direction) {
        return std::unexpected(direction.error());
    }

    p.dir = direction->direction;

    const auto note = [&] {
        if (!direction->stated_by.empty()) {
            p.use.decided_by = RepresentationSource::Config;
            p.use.why += "; direction from " + direction->stated_by;
        }
    };

    switch (kind) {
    case DirectionKind::Callable:
        p.use.why = "a nullable callable, retained if the provider copies it";
        note();
        return {};
    case DirectionKind::Collection:
        p.use.why = "writable pointees in a collection: copied for the call and "
                "returned as updated values";
        note();
        return {};
    case DirectionKind::Span:
        p.use.why = const_elements
                ? "span of const elements: borrowed for the call, read-only"
                : "span of mutable elements: borrowed for the call and the "
                  "updated elements are returned (InOut)";
        note();
        return {};
    default:
        break;
    }

    const bool output = p.dir == Dir::Out;
    switch (p.use.form) {
    case Form::ConstLRef:
        p.use.why = "const T& to a value type: read for the call and copied in";
        break;
    case Form::LRef:
        p.use.why = output && p.written_first
                ? "non-const T& to a value type, assigned before it is "
                  "read in the visible body: an output only"
                : output ? "non-const T& to a value type: an output only"
                     : "non-const T& to a value type: passed in, and the new "
                       "value comes back (InOut; the conservative default)";
        break;
    case Form::ConstPointer:
    case Form::Pointer:
        a.nullable = p.dir != Dir::Out;
        p.use.why = !a.writable ? "const pointer to a single value: nullable, "
                      "copied in for the call"
                : output && p.written_first
                ? "pointer to a single value, dereferenced and assigned "
                  "first: an output only"
                : output ? "pointer to a single value: an output only"
                     : "pointer to a single value: nullable, passed in and the "
                       "new value comes back (InOut)";
        break;
    default:
        p.use.why = "value type by value: copied in";
        break;
    }

    note();
    return {};
}

std::expected<void, std::string> pointer_parameter(const Function &f, const Type &type,
                           Parameter &p, InferContracts &contracts,
                           const StatedFacts &stated) {
    const Indirection &ind = type.indirection;
    p.use.access = {Own::Borrowed, ParentKind::Unknown, 0, ind.writable, ind.nullable};
    const bool buffer = ind.extent != ExtentKind::One;
    DirectionSite site = direction_site(f, p, DirectionKind::Pointer);
    site.buffer = buffer;
    site.output_slot = ind.writable && !buffer && ind.lifetime == Lifetime::Call;
    auto direction = contracts.direction.resolve(site, direction_stated(stated, p.name));
    if (!direction) {
        return std::unexpected(direction.error());
    }

    p.dir = direction->direction;
    if (p.dir == Dir::Out) {
        p.use.access.nullable = false;
    }

    p.use.why = "pointer: " + ind.why +
            (!ind.writable	 ? "; copied in for the call"
             : p.dir == Dir::Out ? (p.written_first ? "; assigned before it is read in the "
                                  "visible body, so an output only"
                                : "; an output only")
                     : "; passed in and the new value comes back (InOut)");

    if (!direction->stated_by.empty()) {
        p.use.decided_by = RepresentationSource::Config;
        p.use.why += "; direction from " + direction->stated_by;
    }

    return {};
}

std::expected<void, std::string> parameter_without_contract(const Extraction &e, const Function &f,
                                Parameter &p, InferContracts &contracts,
                                const StatedFacts &stated) {
    p.dir = Dir::In;
    if (e.types[static_cast<size_t>(p.use.type)].kind == Kind::Pointer) {
        return pointer_parameter(f, e.types[static_cast<size_t>(p.use.type)], p, contracts,
                     stated);
    }

    if (is_class(e, p.use.type)) {
        const auto found = stated.consumes.find(p.name);
        return class_parameter(e, f, p, contracts.consume,
                       found == stated.consumes.end() ? ConsumeDirectives{}
                                      : found->second);
    }

    return value_parameter(e, f, p, contracts, stated);
}

std::expected<void, std::string> parameter(const Extraction &e, const Function &f, Parameter &p,
                       InferContracts &contracts, const StatedFacts &stated) {
    if (auto done = parameter_without_contract(e, f, p, contracts, stated); !done) {
        return done;
    }

    if (!p.use.contract.empty()) {
        if (p.use.lifetime != Lifetime::Call) {
            const std::string call = "borrowed for the call";
            if (const size_t at = p.use.why.find(call); at != std::string::npos) {
                p.use.why.replace(at, call.size(),
                          "borrowed, and kept by the callee");
            }
        }

        p.use.why += "; " + p.use.contract;
    }

    return {};
}

Own native_ownership(const Type &type, const TypeUse &use) {
    if (type.kind == Kind::Pointer || type.borrowed_vector || type.container == "span") {
        return Own::Borrowed;
    }

    return traits_of(use.form).own;
}

const char *lifetime_text(const ResultOwnership &ownership) {
    switch (ownership.parent) {
    case ParentKind::Self:
        return "; valid while the object it came from is, which the handle keeps alive "
               "(Borrowed Self)";
    case ParentKind::Static:
        return "; valid for the whole program (Borrowed Static)";
    case ParentKind::Param:
        return "; valid while the argument it came from is (Borrowed Param)";
    case ParentKind::Unknown:
        break;
    }

    return "; its lifetime is not known (Borrowed Unknown)";
}

OwnershipSite ownership_site(const Extraction &e, const Function &f) {
    const Type &type = e.types[static_cast<size_t>(f.ret.type)];
    OwnershipSite site;
    static_cast<SignaturePosition &>(site) = result_position(f);
    site.function = f.kind;
    site.has_receiver = is_member(f);
    site.form = f.ret.form;
    site.handle = type.kind == Kind::Class;
    site.borrowed_vector = type.borrowed_vector;
    site.native = native_ownership(type, f.ret);
    for (size_t i = 0; i < f.params.size(); i++) {
        const Parameter &p = f.params[i];
        const FormTraits form = traits_of(p.use.form);
        site.candidates.push_back(
            {p.name, is_class(e, p.use.type) && (form.pointer || form.reference),
             static_cast<int>(i) + (site.has_receiver ? 1 : 0)});
    }

    return site;
}

void describe_result(const Extraction &e, Function &f, const ResultOwnership &resolved);

std::expected<bool, std::string> result(const Extraction &e, Function &f,
                    OwnershipResolver &ownership,
                    const contracts::FactSet &directives) {
    TypeUse &use = f.ret;
    const Kind kind = e.types[static_cast<size_t>(use.type)].kind;
    if (kind == Kind::Callback) {
        use.access = {Own::Owned, ParentKind::Unknown, 0, false, true};
        use.why = "a nullable callable result owned by the consumer";
        return false;
    }

    if (kind == Kind::Unit) {
        use.access = {Own::Owned, ParentKind::Unknown, 0, false, false};
        use.why = "no result";
        return false;
    }

    auto resolved = ownership.resolve(ownership_site(e, f), directives);
    if (!resolved) {
        return std::unexpected(resolved.error());
    }

    describe_result(e, f, *resolved);
    if (!resolved->parent_by.empty() && use.access.own == Own::Borrowed) {
        use.decided_by = RepresentationSource::Config;
        use.why += "; parent from " + resolved->parent_by;
    }

    if (resolved->own == Own::Owned && use.access.own == Own::Borrowed) {
        use.access = {Own::Owned, ParentKind::Unknown, 0, use.access.writable,
                  use.access.nullable};
        use.why = "raw pointer result: the consumer takes ownership of the object";
    }

    return resolved->parent_stated;
}

void describe_result(const Extraction &e, Function &f, const ResultOwnership &resolved) {
    TypeUse &use = f.ret;
    const Kind kind = e.types[static_cast<size_t>(use.type)].kind;
    const ParentKind parent = resolved.parent;
    const int parent_param = resolved.parent_param;
    const char *lifetime = lifetime_text(resolved);
    auto borrowed = [&](bool writable, bool nullable) {
        use.access = {Own::Borrowed, parent, parent_param, writable, nullable};
    };

    const bool cls = kind == Kind::Class;
    const Type &type = e.types[static_cast<size_t>(use.type)];

    if (kind == Kind::Pointer) {
        borrowed(false, type.indirection.nullable);
        use.why = "pointer result: " + type.indirection.why +
              "; copied before returning to the consumer";
        return;
    }

    if (type.borrowed_vector) {
        const auto &item = e.types[static_cast<size_t>(type.args[0])];
        borrowed(use.form == Form::LRef || item.cxx.ends_with(" *") ||
                 item.container == "shared_ptr",
             false);
        use.why = "vector of borrowed class handles whose receiver keeps their "
              "storage alive";
        return;
    }

    if (type.container == "span") {
        borrowed(!type.const_element, false);
        use.why = "span result: borrowed storage, copied before returning to the "
              "consumer";
        return;
    }

    switch (use.form) {
    case Form::Value:
        use.access = {Own::Owned, ParentKind::Unknown, 0, cls, false};
        use.why =
            cls ? "class by value: a new owned handle" : "value type by value: copied out";
        break;
    case Form::UniquePtr:
        use.access = {Own::Owned, ParentKind::Unknown, 0, true,
                  f.kind != FunctionKind::Ctor};
        use.why = f.kind == FunctionKind::Ctor
                  ? "constructor: a new owned handle"
                  : "unique_ptr<T> result: the consumer owns the object; may be null";
        break;
    case Form::SharedPtr:
        use.access = {Own::Shared, ParentKind::Unknown, 0, true, true};
        use.why = "shared_ptr<T> result: shared with the provider; may be null";
        break;
    case Form::WeakPtr:
        use.access = {Own::Weak, ParentKind::Unknown, 0, true, false};
        use.why = "weak_ptr<T> result: observes an object the provider owns";
        break;
    case Form::ConstLRef:
        borrowed(false, false);
        use.why = std::string("const T& result: borrowed, never null, read-only") +
              (cls ? lifetime : "; copied out");
        break;
    case Form::LRef:
        borrowed(true, false);
        use.why = std::string("T& result: borrowed, never null, may be modified") +
              (cls ? lifetime : "; copied out");
        break;
    case Form::ConstPointer:
    case Form::Pointer:
        borrowed(use.form == Form::Pointer, true);
        use.why = std::string("raw pointer result: borrowed and nullable (the "
                      "conservative default)") +
              (cls ? lifetime : "; copied out");
        break;
    }
}

} // namespace

std::expected<void, std::string> infer_function(const Extraction &e, Function &f,
                        std::vector<Warning> &warnings,
                        InferContracts &contracts,
                        const StatedFacts &stated) {
    for (Parameter &p : f.params) {
        if (auto done = parameter(e, f, p, contracts, stated); !done) {
            return done;
        }
    }

    auto parent_stated = result(e, f, contracts.ownership, stated.result);
    if (!parent_stated) {
        return std::unexpected(parent_stated.error());
    }

    if (!*parent_stated && is_class(e, f.ret.type) && f.ret.access.own == Own::Borrowed &&
        f.ret.access.parent == ParentKind::Unknown) {
        warnings.push_back({f.qualified_name(), f.where.file, f.where.line,
                    "returns a borrowed handle with no known lifetime; the "
                    "handle keeps no owner alive"});
    }

    return {};
}

void infer(Extraction &e) {
    auto ownership = OwnershipResolver::make({});
    auto direction = DirectionResolver::make({}, {});
    auto consume = ConsumeResolver::make({}, {});
    InferContracts contracts{*ownership, *direction, *consume};

    for (Function &f : e.functions) {
        // Cannot contradict.
        (void)infer_function(e, f, e.warnings, contracts);
    }
}

Receiver receiver_of(const Function &f) {
    Receiver r;
    r.access = {
        Own::Borrowed,
        ParentKind::Unknown,
        0,
        f.kind == FunctionKind::Setter || (f.kind == FunctionKind::Method && !f.const_method),
        false,
    };

    r.why = f.kind == FunctionKind::Method && f.const_method
            ? "the receiver of a const method: borrowed for the call, read-only"
            : "the receiver: borrowed for the call, never null";
    return r;
}

} // namespace xport
