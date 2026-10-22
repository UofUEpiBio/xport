#include "ownership/contract.hpp"

#include <algorithm>

#include "api/vocabulary.hpp"

namespace xport {

namespace {

using contracts::FactSet;
using ownership_facts::ownership;
using ownership_facts::parent;

constexpr std::string_view param_prefix = "param:";

std::expected<contracts::Value, std::string> parse_parent(std::string_view value) {
    if (value == "self" || value == "static" || value == "unknown") {
        return contracts::Value{std::string(value)};
    }

    if (value.starts_with(param_prefix) && value.size() > param_prefix.size()) {
        return contracts::Value{std::string(value)};
    }

    return std::unexpected("self, static, unknown or param:NAME");
}

std::string parent_of(const FactSet &facts) { return contracts::get(facts, parent).value_or(""); }

bool parent_was_stated(const contracts::Origins &origins) {
    const auto origin = origins.find(std::string(parent.name));
    return origin != origins.end() && origin->second.kind == contracts::Origin::Kind::Explicit;
}

const contracts::SchemaBuilder<OwnershipSite> &binding() {
    static const auto builder = [] {
        contracts::SchemaBuilder<OwnershipSite> out("ownership");
        out.choice("function.kind", &OwnershipSite::function)
            .flag("function.has_receiver", &OwnershipSite::has_receiver)
            .choice("result.form", &OwnershipSite::form)
            .flag("result.handle", &OwnershipSite::handle)
            .flag("result.borrowed_vector", &OwnershipSite::borrowed_vector)
            .text("declaration", &OwnershipSite::declaration);

        // The native type settles it. Only a raw pointer to a class may be taken over by
        // the consumer.
        out.fact(ownership, {.asked = [](const OwnershipSite &s) {
                 return s.handle && s.form == Form::Pointer;
             }});
        out.fact(parent, {.depends_on = {ownership},
                  .tags = {"self", "static", "unknown", "param"},
                  .expected = "self, static, unknown or param:NAME",
                  .parse = parse_parent});

        out.constraint(
            "ownership-matches-the-type",
            [](const OwnershipSite &site, const FactSet &facts,
               const contracts::Origins &) -> std::optional<std::string> {
                const auto own = contracts::get(facts, ownership);
                if (own && *own != site.native &&
                !(site.handle && site.form == Form::Pointer &&
                  *own == Own::Owned)) {
                    return "ownership:" + std::string(contracts::label_of(*own)) +
                       " contradicts the result type, which is " +
                       std::string(contracts::label_of(site.native)) +
                       (*own == Own::Owned ? " (only a raw pointer to a class "
                                 "can be taken over)"
                                   : "");
                }
                return std::nullopt;
            });
        out.constraint(
            "a-stated-parent-needs-a-borrowed-class-result",
            [](const OwnershipSite &site, const FactSet &facts,
               const contracts::Origins &origins) -> std::optional<std::string> {
                const std::string stated = parent_of(facts);
                if (stated.empty() || !parent_was_stated(origins)) {
                    return std::nullopt;
                }
                if (contracts::get(facts, ownership) != Own::Borrowed) {
                    return "parent:" + stated +
                       " only applies to a borrowed result, but this one is " +
                       std::string(
                           contracts::label_of(contracts::get(facts, ownership)
                                       .value_or(Own::Owned)));
                }
                if (!site.handle && !site.borrowed_vector) {
                    return "parent:" + stated +
                       " only applies to a class result, but this one is not";
                }
                return std::nullopt;
            });
        out.constraint("parent-self-needs-a-receiver",
                   [](const OwnershipSite &site, const FactSet &facts,
                  const contracts::Origins &) -> std::optional<std::string> {
                       if (contracts::tag_of(parent_of(facts)) == "self" &&
                       !site.has_receiver) {
                           return "parent:self needs a member function, but "
                              "this is a free "
                              "function";
                       }
                       return std::nullopt;
                   });
        out.constraint(
            "parent-param-names-a-class-parameter",
            [](const OwnershipSite &site, const FactSet &facts,
               const contracts::Origins &) -> std::optional<std::string> {
                const std::string stated = parent_of(facts);
                if (contracts::tag_of(stated) != "param") {
                    return std::nullopt;
                }
                const std::string name = stated.substr(param_prefix.size());
                const auto named =
                std::ranges::find(site.candidates, name, &ParentCandidate::name);
                if (named == site.candidates.end()) {
                    return "parent:param:" + name +
                       " names no parameter of this function";
                }
                if (!named->borrowed_handle) {
                    return "parent:param:" + name +
                       " must be a class parameter passed by pointer or "
                       "reference";
                }
                return std::nullopt;
            });
        return out;
    }();
    return builder;
}

const std::vector<std::string> &builtin_rules() {
    static const std::vector<std::string> rules = {
        "modern/member-result-borrows-self: resolved.ownership == 'borrowed' and function.kind "
        "in "
        "['method', 'getter', 'setter'] => parent:self",
    };
    return rules;
}

} // namespace

const contracts::Schema &ownership_schema() {
    static const contracts::Schema schema = binding().schema();
    return schema;
}

contracts::Site ownership_engine_site(const OwnershipSite &site) {
    contracts::Site out = binding().site(site, site.where, site.scope);
    contracts::put(out.inherent, ownership, site.native);
    return out;
}

std::expected<contracts::FactSet, std::string> parse_ownership_facts(std::string_view text) {
    static const contracts::Engine engine = *contracts::Engine::make(ownership_schema());
    return engine.parse_facts(text);
}

OwnershipResolver::OwnershipResolver(contracts::Client client) : client_(std::move(client)) {}
OwnershipResolver::OwnershipResolver(OwnershipResolver &&) noexcept = default;
OwnershipResolver &OwnershipResolver::operator=(OwnershipResolver &&) noexcept = default;
OwnershipResolver::~OwnershipResolver() = default;

std::expected<OwnershipResolver, std::string>
OwnershipResolver::make(const OwnershipSettings &settings) {
    auto client = contracts::Client::make(
        ownership_schema(),
        {settings.facts, settings.rules, "frontend.cxx.ownership_rules", settings.profile},
        builtin_rules());
    if (!client) {
        return std::unexpected(client.error());
    }

    return OwnershipResolver(std::move(*client));
}

std::expected<ResultOwnership, std::string>
OwnershipResolver::resolve(const OwnershipSite &site, const contracts::FactSet &directives) {
    auto resolved = client_.resolve(ownership_engine_site(site), directives,
                    {site.declaration, return_position, ""});
    if (!resolved) {
        return std::unexpected(resolved.error());
    }

    ResultOwnership out;
    out.own = contracts::get(resolved->effective, ownership).value_or(Own::Owned);
    const std::string stated = parent_of(resolved->effective);
    out.parent_stated = !stated.empty();
    if (const auto origin = resolved->origins.find(std::string(parent.name));
        origin != resolved->origins.end()) {
        out.parent_by = contracts::stated_by(origin->second);
    }

    const std::string tag = contracts::tag_of(stated);
    if (tag == "self") {
        out.parent = ParentKind::Self;
    } else if (tag == "static") {
        out.parent = ParentKind::Static;
    } else if (tag == "param") {
        out.parent = ParentKind::Param;
        const std::string name = stated.substr(param_prefix.size());
        for (const ParentCandidate &c : site.candidates) {
            if (c.name == name) {
                out.parent_param = c.index;
            }
        }
    }

    return out;
}

std::vector<std::string> OwnershipResolver::unused() const { return client_.unused(); }

} // namespace xport
