#include "pointer/contract.hpp"

#include <charconv>

#include "api/vocabulary.hpp"

namespace xport {

using contracts::FactSet;
using contracts::Value;

namespace {

std::string_view trim(std::string_view s) {
    while (!s.empty() && (s.front() == ' ' || s.front() == '\t')) {
        s.remove_prefix(1);
    }
    while (!s.empty() && (s.back() == ' ' || s.back() == '\t')) {
        s.remove_suffix(1);
    }

    return s;
}

const char *how_to_state() {
    return "add XPORT_ANNO(\"xport:pointer=...\") to the parameter, or an entry in "
           "frontend.cxx.pointer_facts";
}

std::string missing(const char *fact, const char *choices) {
    return std::string("missing pointer fact '") + fact + "' (" + choices + "); " +
           how_to_state();
}

std::expected<Value, std::string> parse_extent(std::string_view value) {
    constexpr const char *expected = "one, nul, a positive count or param:NAME";
    if (value == "one" || value == "nul") {
        return Value{std::string(value)};
    }

    if (value.starts_with("param:") && value.size() > 6) {
        return Value{"param:" + std::string(trim(value.substr(6)))};
    }

    size_t n = 0;
    const auto [end, error] = std::from_chars(value.data(), value.data() + value.size(), n);
    if (value.empty() || error != std::errc{} || end != value.data() + value.size() || n < 1) {
        return std::unexpected(expected);
    }

    return Value{"count:" + std::to_string(n)};
}

std::expected<Value, std::string> parse_parent(std::string_view value) {
    constexpr const char *expected = "arg followed by a zero-based callback argument index";
    if (!value.starts_with("arg")) {
        return std::unexpected(expected);
    }

    const auto suffix = value.substr(3);
    size_t index = 0;
    const auto [end, error] =
        std::from_chars(suffix.data(), suffix.data() + suffix.size(), index);
    if (suffix.empty() || error != std::errc{} || end != suffix.data() + suffix.size()) {
        return std::unexpected(expected);
    }

    return Value{std::to_string(index)};
}

constexpr std::string_view extent_one = "one";
constexpr std::string_view extent_nul = "nul";
constexpr std::string_view extent_count = "count";
constexpr std::string_view extent_param = "param";

constexpr contracts::Key<std::string> extent_fact{"extent"};
constexpr contracts::Key<bool> nullable_fact{"nullable"};
constexpr contracts::Key<bool> writable_fact{"writable"};
constexpr contracts::Key<Lifetime> lifetime_fact{"lifetime"};
constexpr contracts::Key<Aliasing> alias_fact{"alias"};
constexpr contracts::Key<std::string> parent_fact{"parent"};

bool is_pointer(const PointerSite &site) { return !site.reference; }

std::string extent_text(const FactSet &facts) {
    return contracts::get(facts, extent_fact).value_or("");
}

bool is_one(const FactSet &facts) { return contracts::tag_of(extent_text(facts)) == extent_one; }

int extent_parameter(const PointerSite &site, const std::string &name) {
    for (size_t i = 0; i < site.parameters.size(); i++) {
        if (site.parameters[i] == name && static_cast<int>(i) != site.self_index) {
            return static_cast<int>(i);
        }
    }

    return -1;
}

struct Stated {
    std::string extent;
    std::string kind;
    std::optional<bool> writable;
    bool nullable = false;
    std::optional<Lifetime> lifetime;
    std::optional<Aliasing> alias;

    explicit Stated(const FactSet &facts)
        : extent(extent_text(facts)), kind(contracts::tag_of(extent)),
          writable(contracts::get(facts, writable_fact)),
          nullable(contracts::get(facts, nullable_fact).value_or(false)),
          lifetime(contracts::get(facts, lifetime_fact)),
          alias(contracts::get(facts, alias_fact)) {}

    bool is_writable() const { return writable.value_or(false); }
};

using Complaint = std::optional<std::string>;

void add_constraints(contracts::SchemaBuilder<PointerSite> &out) {
    const auto add = [&out](std::string name,
                Complaint (*check)(const PointerSite &, const Stated &)) {
        out.constraint(
            std::move(name),
            [check](const PointerSite &site, const FactSet &facts,
                const contracts::Origins &) { return check(site, Stated(facts)); });
    };

    add("writable-needs-a-writable-pointee",
        [](const PointerSite &site, const Stated &s) -> Complaint {
            if (s.writable == true && site.pointee_const) {
                return "writable:true contradicts the const pointee";
            }
            return std::nullopt;
        });
    add("a-reference-has-extent-one",
        [](const PointerSite &site, const Stated &s) -> Complaint {
            if (site.reference && s.kind != extent_one) {
                return "a reference always refers to one value, so its extent must be "
                   "one";
            }
            return std::nullopt;
        });
    add("extent-param-names-another-parameter",
        [](const PointerSite &site, const Stated &s) -> Complaint {
            if (site.reference || s.kind != extent_param) {
                return std::nullopt;
            }
            if (!site.top_level_parameter) {
                return "extent:param:NAME only works when the pointer is a whole "
                   "parameter, not inside a collection or callable";
            }
            const std::string name = s.extent.substr(std::string("param:").size());
            if (extent_parameter(site, name) < 0) {
                return "extent:param:" + name +
                   " must name another parameter of this function";
            }
            return std::nullopt;
        });
    add("a-reference-is-never-null", [](const PointerSite &site, const Stated &s) -> Complaint {
        if (site.reference && s.nullable) {
            return "a reference cannot be nullable";
        }

        return std::nullopt;
    });
    add("a-buffer-is-never-null", [](const PointerSite &site, const Stated &s) -> Complaint {
        if (!site.reference && s.kind != extent_one && s.nullable) {
            return "a buffer is storage the call needs, so it cannot be nullable";
        }

        return std::nullopt;
    });
    add("provider-storage-lasts-the-call",
        [](const PointerSite &site, const Stated &s) -> Complaint {
            if (!site.input && s.lifetime && *s.lifetime != Lifetime::Call) {
                return "lifetime:" + std::string(contracts::label_of(*s.lifetime)) +
                   " is not possible: the provider's storage is copied before the "
                   "call "
                   "returns";
            }
            return std::nullopt;
        });
    add("object-lifetime-needs-an-object",
        [](const PointerSite &site, const Stated &s) -> Complaint {
            if (site.input && s.lifetime == Lifetime::Object && !site.has_object) {
                return "lifetime:object needs a receiver or constructed object to hold "
                   "the "
                   "storage; a free function can use lifetime:call or "
                   "lifetime:program";
            }
            return std::nullopt;
        });
    add("identity-aliasing-needs-another-pointer",
        [](const PointerSite &site, const Stated &s) -> Complaint {
            if (s.is_writable() && !site.nested && s.alias == Aliasing::Identity) {
                return "alias:identity needs another pointer in the same value to "
                   "alias "
                   "with";
            }
            return std::nullopt;
        });
    add("identity-aliasing-is-unsupported",
        [](const PointerSite &site, const Stated &s) -> Complaint {
            if (s.is_writable() && site.nested && s.alias == Aliasing::Identity) {
                return "alias:identity is not supported yet (the shim cannot share "
                   "pointee "
                   "slots)";
            }
            return std::nullopt;
        });
    // An unknown lifetime is not `call`, so a writable input pointer needs one stated.
    add("a-writable-input-cannot-outlive-the-call",
        [](const PointerSite &site, const Stated &s) -> Complaint {
            if (site.input && s.is_writable() && s.lifetime != Lifetime::Call) {
                return "a writable pointer cannot outlive the call: the provider's "
                   "later "
                   "writes would not reach the consumer (use writable:false or "
                   "lifetime:call)";
            }
            return std::nullopt;
        });
    add("provider-storage-is-not-writable",
        [](const PointerSite &site, const Stated &s) -> Complaint {
            if (!site.input && s.is_writable()) {
                return "a writable pointer into provider storage needs write-through, "
                   "which is not supported; state writable:false to copy it as a "
                   "snapshot";
            }
            return std::nullopt;
        });
}

const contracts::SchemaBuilder<PointerSite> &binding() {
    static const auto builder = [] {
        contracts::SchemaBuilder<PointerSite> out("pointer");
        out.choice("function.kind", &PointerSite::function)
            .flag("function.has_object", &PointerSite::has_object)
            .choice("param.form",
                [](const PointerSite &s) {
                    return s.reference ? PointerForm::Reference
                               : PointerForm::Pointer;
                })
            .choice("param.pointee", &PointerSite::pointee)
            .flag("param.const", &PointerSite::pointee_const)
            .choice("param.direction",
                [](const PointerSite &s) { return s.input ? Flow::In : Flow::Out; })
            .flag("param.nested", &PointerSite::nested)
            .flag("param.top_level", &PointerSite::top_level_parameter)
            .flag("param.next_is_integer", &PointerSite::next_is_integer)
            .flag("evidence.body_visible",
              [](const PointerSite &s) { return s.evidence.body_visible; })
            .flag("evidence.stored_into_member",
              [](const PointerSite &s) { return s.evidence.stored_into_member; })
            .flag("evidence.escapes",
              [](const PointerSite &s) { return s.evidence.escapes; })
            .flag("evidence.only_read",
              [](const PointerSite &s) { return s.evidence.only_read; })
            .flag("attr.nonnull", [](const PointerSite &s) { return s.evidence.nonnull; })
            // No capture attribute is the unknown value, which a rule compares with 'none'.
            .choice("attr.capture",
                {{"none", Value{}},
                 {"this", Value{std::string("this")}},
                 {"global", Value{std::string("global")}}},
                [](const PointerSite &s) {
                    return !s.evidence.captured ? Value{}
                       : *s.evidence.captured == Lifetime::Object
                           ? Value{std::string("this")}
                           : Value{std::string("global")};
                })
            .text("declaration", &PointerSite::declaration);

        out.fact(extent_fact,
             {.tags = {"one", "count", "param", "nul"},
              .parse = parse_extent,
              .asked = is_pointer,
              .required = [](const PointerSite &s,
                     const FactSet &) { return is_pointer(s); },
              .missing =
                  [](const PointerSite &) {
                      return missing(
                      "extent", "extent:one for a single value, extent:N, "
                            "extent:param:NAME or extent:nul for a buffer");
                  }});
        out.fact(nullable_fact,
             {.depends_on = {extent_fact},
              .asked = is_pointer,
              .required =
                  [](const PointerSite &s, const FactSet &resolved) {
                      return is_pointer(s) && is_one(resolved);
                  },
              .missing =
                  [](const PointerSite &) {
                      return missing("nullable", "nullable:true or nullable:false");
                  }});
        out.fact(writable_fact,
             {.asked = [](const PointerSite &s) { return !s.pointee_const; },
              .required = [](const PointerSite &s,
                     const FactSet &) { return !s.pointee_const; },
              .missing =
                  [](const PointerSite &) {
                      return missing("writable", "writable:true or writable:false");
                  }});
        out.fact(lifetime_fact,
             {.expected = "call, object or program",
              .asked = [](const PointerSite &s) { return s.input; },
              .required = [](const PointerSite &s, const FactSet &) { return s.input; },
              .missing =
                  [](const PointerSite &) {
                      return missing(
                      "lifetime",
                      "lifetime:call, lifetime:object or lifetime:program");
                  }});
        out.fact(
            alias_fact,
            {.expected = "unique or identity",
             .asked = [](const PointerSite &s) { return !s.pointee_const && s.nested; },
             .required =
             [](const PointerSite &s, const FactSet &resolved) {
                 return s.nested && contracts::get(resolved, writable_fact) == true;
             },
             .missing =
             [](const PointerSite &) {
                 return missing("alias",
                        "alias:unique if no two elements share a pointee, "
                        "alias:identity if they may");
             }});
        out.fact(parent_fact,
             {.rules_may_set = false, .free_text = true, .parse = parse_parent});

        add_constraints(out);
        return out;
    }();
    return builder;
}

} // namespace

const contracts::Schema &pointer_schema() {
    static const contracts::Schema schema = binding().schema();
    return schema;
}

namespace {

contracts::Engine &parsing_engine() {
    static contracts::Engine engine = *contracts::Engine::make(pointer_schema());
    return engine;
}

} // namespace

void PointerFacts::overlay(const PointerFacts &stronger) {
    if (stronger.extent) {
        extent = stronger.extent;
        count = stronger.count;
        extent_param = stronger.extent_param;
    }

    if (stronger.nullable) {
        nullable = stronger.nullable;
    }

    if (stronger.writable) {
        writable = stronger.writable;
    }

    if (stronger.lifetime) {
        lifetime = stronger.lifetime;
    }

    if (stronger.aliasing) {
        aliasing = stronger.aliasing;
    }

    if (stronger.callback_parent) {
        callback_parent = stronger.callback_parent;
    }
}

FactSet to_fact_set(const PointerFacts &facts) {
    FactSet out;
    if (facts.extent) {
        switch (*facts.extent) {
        case ExtentKind::One:
            contracts::put(out, extent_fact, std::string(extent_one));
            break;
        case ExtentKind::NulTerminated:
            contracts::put(out, extent_fact, std::string(extent_nul));
            break;
        case ExtentKind::Count:
            contracts::put(out, extent_fact,
                       std::string(extent_count) + ":" +
                       std::to_string(facts.count));
            break;
        case ExtentKind::FromParam:
            contracts::put(out, extent_fact,
                       std::string(extent_param) + ":" + facts.extent_param);
            break;
        }
    }

    if (facts.nullable) {
        contracts::put(out, nullable_fact, *facts.nullable);
    }

    if (facts.writable) {
        contracts::put(out, writable_fact, *facts.writable);
    }

    if (facts.lifetime) {
        contracts::put(out, lifetime_fact, *facts.lifetime);
    }

    if (facts.aliasing) {
        contracts::put(out, alias_fact, *facts.aliasing);
    }

    if (facts.callback_parent) {
        contracts::put(out, parent_fact, std::to_string(*facts.callback_parent));
    }

    return out;
}

PointerFacts to_pointer_facts(const FactSet &set) {
    PointerFacts out;
    if (const std::string extent = extent_text(set); !extent.empty()) {
        const std::string kind = contracts::tag_of(extent);
        const std::string payload =
            extent.size() > kind.size() ? extent.substr(kind.size() + 1) : std::string();
        if (kind == extent_one) {
            out.extent = ExtentKind::One;
        } else if (kind == extent_nul) {
            out.extent = ExtentKind::NulTerminated;
        } else if (kind == extent_count) {
            out.extent = ExtentKind::Count;
            out.count = std::stoul(payload);
        } else {
            out.extent = ExtentKind::FromParam;
            out.extent_param = payload;
        }
    }

    out.nullable = contracts::get(set, nullable_fact);
    out.writable = contracts::get(set, writable_fact);
    out.lifetime = contracts::get(set, lifetime_fact);
    out.aliasing = contracts::get(set, alias_fact);
    if (const auto parent = contracts::get(set, parent_fact); parent && !parent->empty()) {
        out.callback_parent = std::stoul(*parent);
    }

    return out;
}

std::expected<PointerFacts, std::string> parse_pointer_facts(std::string_view text) {
    auto set = parsing_engine().parse_facts(text);
    if (!set) {
        return std::unexpected(set.error());
    }

    return to_pointer_facts(*set);
}

std::expected<std::vector<contracts::Entry>, std::string>
parse_pointer_entries(const std::vector<std::string> &entries) {
    return contracts::parse_entries(parsing_engine(), entries);
}

contracts::Site pointer_engine_site(const PointerSite &site) {
    contracts::Site out = binding().site(site, site.where, site.scope);

    if (site.reference) {
        contracts::put(out.inherent, extent_fact, std::string(extent_one));
    }

    if (site.pointee_const) {
        contracts::put(out.inherent, writable_fact, false);
    }

    if (!site.input) {
        contracts::put(out.inherent, lifetime_fact, Lifetime::Call);
    }

    const Evidence &e = site.evidence;
    if (e.nonnull && site.path.empty()) {
        contracts::put_evidence(out, nullable_fact, false,
                    "evidence: the nonnull attribute");
    }

    if (site.input) {
        if (e.captured) {
            contracts::put_evidence(
                out, lifetime_fact, *e.captured,
                std::string("evidence: lifetime_capture_by(") +
                (*e.captured == Lifetime::Object ? "this" : "global") + ")");
        } else {
            const bool member_function = site.function == FunctionClass::Ctor ||
                             site.function == FunctionClass::Method;
            // A reference is only kept if something is bound to it or takes its
            // address; copying it keeps nothing.
            const bool kept =
                site.reference ? e.stored_by_address : e.stored_into_member;
            if (kept && member_function && site.has_object) {
                contracts::put_evidence(out, lifetime_fact, Lifetime::Object,
                            "evidence: the body stores it in a member");
            }
        }
    }

    return out;
}

Indirection lower_pointer(const PointerSite &site, const contracts::Resolution &resolution) {
    const FactSet &facts = resolution.effective;
    Indirection out;
    std::vector<std::string> why;

    // A const pointee is read-only, whatever it says.
    const std::optional<bool> stated_writable = contracts::get(facts, writable_fact);
    out.writable = stated_writable.value_or(false);
    if (!out.writable && !site.pointee_const) {
        why.push_back("treated as read-only by declaration of the contract");
    }

    why.push_back(out.writable ? "pointee writable" : "pointee read-only");

    if (site.reference) {
        out.extent = ExtentKind::One;
        why.push_back("a reference refers to one value");
    } else {
        const PointerFacts pointer = to_pointer_facts(facts);
        out.extent = *pointer.extent;
        out.count = pointer.count;
        if (out.extent == ExtentKind::FromParam) {
            out.param = extent_parameter(site, pointer.extent_param);
        }

        why.push_back("extent given");
    }

    out.nullable = contracts::get(facts, nullable_fact).value_or(false);
    why.push_back(out.nullable ? "may be null" : "never null");

    if (!site.input) {
        out.lifetime = Lifetime::Call;
        why.push_back("provider storage is copied when read");
    } else {
        out.lifetime = *to_pointer_facts(facts).lifetime;
        why.push_back("lifetime given");
    }

    // Aliasing only shows when a write can be seen through another pointer: several pointers in
    // one value.
    if (!out.writable) {
        out.aliasing = Aliasing::Unique;
        why.push_back("read-only, so aliasing cannot be observed");
    } else if (!site.nested) {
        out.aliasing = Aliasing::Unique;
        why.push_back("one pointee per use");
    } else {
        out.aliasing = *to_pointer_facts(facts).aliasing;
        why.push_back("aliasing given");
    }

    std::string joined;
    for (const std::string &part : why) {
        joined += (joined.empty() ? "" : "; ") + part;
    }

    out.why = std::move(joined);
    return out;
}

std::expected<Indirection, std::string>
assemble_pointer(const PointerSite &site, PointerFacts facts, const PointerFacts &inline_facts) {
    static contracts::Engine engine = *contracts::Engine::make(pointer_schema());
    auto resolved =
        engine.resolve(pointer_engine_site(site), {{"annotation", to_fact_set(inline_facts)},
                               {"config contract", to_fact_set(facts)}});
    if (!resolved) {
        return std::unexpected(resolved.error());
    }

    auto out = lower_pointer(site, *resolved);
    // Who decided: inline wins over configuration wins over the declaration itself.
    facts.overlay(inline_facts);
    out.decided_by = !inline_facts.empty() ? RepresentationSource::Inline
             : !facts.empty()      ? RepresentationSource::Config
                           : RepresentationSource::Inferred;
    return out;
}

} // namespace xport
