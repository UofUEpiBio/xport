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
