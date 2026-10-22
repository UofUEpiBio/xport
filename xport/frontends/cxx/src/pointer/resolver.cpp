#include "pointer/resolver.hpp"

#include <set>

namespace xport {

namespace {
std::string join(const std::vector<std::string> &parts, const std::string &separator) {
    std::string out;
    for (size_t i = 0; i < parts.size(); i++) {
        out += (i > 0 ? separator : "") + parts[i];
    }

    return out;
}
} // namespace

static const std::vector<std::string> &modern_rules() {
    // clang-format off
    static const std::vector<std::string> rules = {
        // Assumes a raw pointer to a non-class value points to one element. If the next
        // parameter
        // has an integer type, the rule leaves the extent unresolved because the pointer might
        // refer to a buffer.
        "modern/pointer-is-one-object: param.form == 'pointer' and param.pointee != 'class' and not param.next_is_integer => extent:one",

        "modern/free-call-scoped: param.form == 'pointer' and function.kind in ['free', 'static'] and not evidence.escapes and not evidence.stored_into_member => lifetime:call",

        "modern/body-proves-call: param.form == 'pointer' and evidence.body_visible and evidence.only_read => lifetime:call",

        "modern/reference-call-scoped: param.form == 'reference' => lifetime:call",

        "modern/single-pointer-nullable: param.form == 'pointer' and resolved.extent == 'one' => nullable:true",

        "modern/nonconst-pointee-writable: not param.const => writable:true",
    };
    // clang-format on

    return rules;
}

struct PointerContractResolver::Impl {
    contracts::Engine engine;
    contracts::EntryTable contracts;
    RuleProfile profile = RuleProfile::Modern;
    PositionLedger ledger;

    explicit Impl(contracts::Engine e) : engine(std::move(e)) {}

    PointerFacts configured(const PointerSite &site, bool &any) {
        return to_pointer_facts(
            contracts.lookup(site.declaration, site.parameter, site.path, any));
    }
};

PointerContractResolver::PointerContractResolver(std::unique_ptr<Impl> impl)
    : impl_(std::move(impl)) {}
PointerContractResolver::PointerContractResolver(PointerContractResolver &&) noexcept = default;
PointerContractResolver &
PointerContractResolver::operator=(PointerContractResolver &&) noexcept = default;
PointerContractResolver::~PointerContractResolver() = default;

std::expected<PointerContractResolver, std::string>
PointerContractResolver::make(const PointerContractSettings &settings) {
    auto engine = contracts::Engine::make(pointer_schema());
    if (!engine) {
        return std::unexpected("internal: the pointer schema: " + engine.error());
    }

    auto impl = std::make_unique<Impl>(std::move(*engine));
    impl->profile = settings.profile;
    auto entries = parse_pointer_entries(settings.contracts);
    if (!entries) {
        return std::unexpected(entries.error());
    }

    impl->contracts = contracts::EntryTable(std::move(*entries));
    if (auto loaded = impl->engine.load_rules(impl->profile, modern_rules(), settings.rules);
        !loaded) {
        return std::unexpected("frontend.cxx.pointer_rules: " + loaded.error());
    }

    return PointerContractResolver(std::move(impl));
}

std::expected<Indirection, std::string>
PointerContractResolver::resolve_pointer(const PointerSite &site, const PointerFacts &inline_facts,
                     const PointerFacts &directives,
                     RepresentationSource source) {
    Impl &m = *impl_;
    m.ledger.record(site.declaration, site.instance, site.parameter, site.path);
    bool any_config = false;
    const PointerFacts config = m.configured(site, any_config);
    PointerFacts facts = config;
    facts.overlay(inline_facts);
    if (facts.callback_parent) {
        return std::unexpected(site.where +
                       ": parent applies only to a borrowed callback result");
    }

    if ((directives.nullable && facts.nullable && directives.nullable != facts.nullable) ||
        (directives.writable && facts.writable && directives.writable != facts.writable)) {
        return std::unexpected(site.where +
                       ": directive conflicts with an explicit pointer contract");
    }

    auto resolved =
        m.engine.resolve(pointer_engine_site(site), {{"directive", to_fact_set(directives)},
                             {"annotation", to_fact_set(inline_facts)},
                             {"config contract", to_fact_set(config)}});
    if (!resolved) {
        return std::unexpected(resolved.error());
    }

    Indirection out = lower_pointer(site, *resolved);
    out.decided_by = !directives.empty()			  ? source
             : !inline_facts.empty()		  ? RepresentationSource::Inline
             : (any_config || resolved->project_rule) ? RepresentationSource::Config
                                  : RepresentationSource::Inferred;
    if (!resolved->reasons.empty()) {
        out.why += "; " + join(resolved->reasons, "; ");
    }

    return out;
}

std::expected<PointerContractResolver::HandleAnswer, std::string>
PointerContractResolver::resolve_handle(const PointerSite &site, const PointerFacts &inline_facts) {
    Impl &m = *impl_;
    m.ledger.record(site.declaration, site.instance, site.parameter, site.path);
    bool any_config = false;
    PointerFacts facts = m.configured(site, any_config);
    facts.overlay(inline_facts);
    if (facts.extent || facts.nullable || facts.writable || facts.aliasing ||
        facts.callback_parent) {
        return std::unexpected(
            site.where +
            ": only lifetime can be stated for a pointer to a class (it is a handle)");
    }

    contracts::Request request;
    request.only = std::set<std::string>{"lifetime"};
    request.validate = false;
    auto resolved = m.engine.resolve(pointer_engine_site(site),
                     {{"annotation", to_fact_set(facts)}}, request);
    if (!resolved) {
        return std::unexpected(resolved.error());
    }

    const PointerFacts decided = to_pointer_facts(resolved->facts);
    HandleAnswer answer;
    if (!decided.lifetime) {
        return std::unexpected(site.where +
                       ": missing pointer fact 'lifetime' (lifetime:call, "
                       "lifetime:object or lifetime:program; a pointer to a "
                       "class may be stored by the callee, which the signature "
                       "cannot say); state it with "
                       "XPORT_ANNO(\"xport:pointer=lifetime:call\") or "
                       "frontend.cxx.pointer_facts");
    }

    answer.lifetime = *decided.lifetime;
    if (answer.lifetime == Lifetime::Object && !site.has_object) {
        return std::unexpected(
            site.where +
            ": lifetime:object needs a receiver or constructed object to keep the argument "
            "alive; a free function can use lifetime:call or lifetime:program");
    }

    answer.reason =
        std::string("lifetime ") +
        (answer.lifetime == Lifetime::Call ? "call"
         : answer.lifetime == Lifetime::Object
         ? "object (the receiver keeps the argument's handle alive)"
         : "program (the argument's handle is kept alive forever)") +
        (resolved->reasons.empty() ? " (stated)" : " (" + join(resolved->reasons, "; ") + ")");
    return answer;
}

std::expected<size_t, std::string>
PointerContractResolver::callback_result_parent(const PointerSite &site,
                        const PointerFacts &inline_facts) {
    bool any_config = false;
    PointerFacts facts = impl_->configured(site, any_config);
    facts.overlay(inline_facts);
    if (!facts.callback_parent) {
        return std::unexpected(site.where +
                       ": borrowed callback results require parent:argN");
    }

    if (facts.extent || facts.nullable || facts.writable || facts.aliasing || facts.lifetime) {
        return std::unexpected(site.where +
                       ": only parent applies to a borrowed callback result");
    }

    note_fixed(site.declaration, site.instance, site.parameter, site.path);
    return *facts.callback_parent;
}

void PointerContractResolver::note_fixed(const std::string &declaration,
                     const std::string &instance, const std::string &parameter,
                     const std::string &path) {
    impl_->ledger.record(declaration, instance, parameter, path);
}

namespace {

void sites_in(const Extraction &e, int type, const std::string &path, std::vector<std::string> &out,
          bool returned = false) {
    const Type &t = e.types[static_cast<size_t>(type)];
    const std::string child = path.empty() ? "elem" : path + ".elem";
    switch (t.kind) {
    case Kind::Pointer:
        if (!t.callback_inout) {
            out.push_back(path);
        }

        break;
    case Kind::Optional:
    case Kind::Variant:
    case Kind::Tuple:
    case Kind::Array:
    case Kind::Accessor:
        for (int arg : t.args) {
            sites_in(e, arg, child, out);
        }

        break;
    case Kind::Callback:
        for (size_t i = 0; i < t.args.size(); i++) {
            const std::string name = i == 0 ? "result" : "arg" + std::to_string(i - 1);
            const std::string at = path.empty() ? name : path + "." + name;
            const auto form = e.types[static_cast<size_t>(t.args[i])].callback_handle;
            if (i == 0 && form == CallbackHandleForm::BorrowedResult) {
                out.push_back(at);
            }

            if (returned && i != 0 &&
                (form == CallbackHandleForm::Pointer ||
                 form == CallbackHandleForm::Reference)) {
                out.push_back(at);
            }

            sites_in(e, t.args[i], at, out);
        }

        break;
    default:
        break;
    }
}

} // namespace

std::expected<void, std::string> PointerContractResolver::audit(const Extraction &e) const {
    std::vector<std::string> missing;
    auto require = [&](const Function &f, const std::string &parameter,
               const std::string &path) {
        const std::string instance = f.where.file + ":" + std::to_string(f.where.line);
        const auto declaration =
            f.native_qualified_name.empty() ? f.qualified_name() : f.native_qualified_name;
        if (!impl_->ledger.contains(declaration, instance, parameter, path)) {
            missing.push_back(f.qualified_name() + ": " + parameter +
                      (path.empty() ? "" : " at " + path));
        }
    };
    for (const Function &f : e.functions) {
        for (const Parameter &p : f.params) {
            const Type &t = e.types[static_cast<size_t>(p.use.type)];
            const bool indirect =
                p.use.form == Form::LRef || p.use.form == Form::ConstLRef ||
                p.use.form == Form::Pointer || p.use.form == Form::ConstPointer;
            if (t.kind == Kind::Class) {
                if (indirect) {
                    require(f, p.name, "");
                }

                continue;
            }

            std::vector<std::string> paths;
            sites_in(e, p.use.type, "", paths);
            for (const std::string &path : paths) {
                require(f, p.name, path);
            }
        }

        std::vector<std::string> paths;
        sites_in(e, f.ret.type, "", paths, true);
        for (const std::string &path : paths) {
            require(f, "return", path);
        }
    }

    if (missing.empty()) {
        return {};
    }

    std::string message = "internal error: the pointer rules were not consulted for";
    for (size_t i = 0; i < missing.size() && i < 5; i++) {
        message += "\n  " + missing[i];
    }

    return std::unexpected(message);
}

std::vector<std::string> PointerContractResolver::unused() const {
    std::vector<std::string> out = impl_->contracts.unused("pointer");
    for (std::string &message : impl_->engine.unused_rules()) {
        out.push_back(std::move(message));
    }

    return out;
}

RuleProfile PointerContractResolver::profile() const { return impl_->profile; }

} // namespace xport
