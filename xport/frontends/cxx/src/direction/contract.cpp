#include "direction/contract.hpp"

#include "api/vocabulary.hpp"

namespace xport {

namespace {

using contracts::FactSet;
using direction_facts::direction;

bool settled_by_type(const DirectionSite &site) {
    return !(site.writable &&
         (site.kind == DirectionKind::Value || site.kind == DirectionKind::Pointer));
}

const contracts::SchemaBuilder<DirectionSite> &binding() {
    static const auto builder = [] {
        contracts::SchemaBuilder<DirectionSite> out("direction");
        out.choice("function.kind", &DirectionSite::function)
            .choice("param.kind", &DirectionSite::kind)
            .choice("param.form", &DirectionSite::form)
            .flag("param.writable", &DirectionSite::writable)
            .flag("param.buffer", &DirectionSite::buffer)
            .flag("evidence.written_first", &DirectionSite::written_first)
            .text("declaration", &DirectionSite::declaration);

        // Only a parameter the callee may write has a choice to make; the type settles the
        // rest.
        out.fact(direction,
             {.asked = [](const DirectionSite &s) { return !settled_by_type(s); },
              .required = [](const DirectionSite &s,
                     const FactSet &) { return !settled_by_type(s); },
              .missing =
                  [](const DirectionSite &) {
                      return std::string(
                      "missing direction fact (direction:in, direction:out or "
                      "direction:inout); add an entry to "
                      "frontend.cxx.direction_facts "
                      "or a direction rule, or set frontend.cxx.profile = "
                      "\"modern\"");
                  }});

        out.constraint(
            "direction-needs-a-writable-parameter",
            [](const DirectionSite &site, const FactSet &facts,
               const contracts::Origins &) -> std::optional<std::string> {
                const auto stated = contracts::get(facts, direction);
                if (stated && *stated != Dir::In && !site.writable) {
                    return "direction:" +
                       std::string(contracts::label_of(*stated)) +
                       " needs a parameter the callee can write, but "
                       "this one is read-only";
                }
                return std::nullopt;
            });
        out.constraint(
            "out-needs-an-output-slot",
            [](const DirectionSite &site, const FactSet &facts,
               const contracts::Origins &) -> std::optional<std::string> {
                if (contracts::get(facts, direction) == Dir::Out && !site.output_slot) {
                    return "direction:out needs a single non-const reference "
                       "or pointer that the call can fill; this "
                       "parameter is also read by the callee";
                }
                return std::nullopt;
            });
        out.constraint(
            "in-cannot-hide-a-collections-updates",
            [](const DirectionSite &site, const FactSet &facts,
               const contracts::Origins &) -> std::optional<std::string> {
                if (contracts::get(facts, direction) == Dir::In &&
                (site.kind == DirectionKind::Collection ||
                 (site.kind == DirectionKind::Span && !site.const_elements))) {
                    return "direction:in is not possible here: the callee's "
                       "changes to this collection come back as updated "
                       "values";
                }
                return std::nullopt;
            });
        return out;
    }();
    return builder;
}

const std::vector<std::string> &conventions() {
    static const std::vector<std::string> rules = {
        "modern/assigned-before-read-is-output: evidence.written_first and not param.buffer "
        "=> direction:out",
        "modern/writable-is-inout: param.writable => direction:inout",
    };
    return rules;
}

} // namespace

const contracts::Schema &direction_schema() {
    static const contracts::Schema schema = binding().schema();
    return schema;
}

contracts::Site direction_engine_site(const DirectionSite &site) {
    contracts::Site out = binding().site(site, site.where, site.scope);

    if (!site.writable || site.kind == DirectionKind::Callable) {
        contracts::put(out.inherent, direction, Dir::In);
    } else if (site.kind == DirectionKind::Collection) {
        contracts::put(out.inherent, direction, Dir::InOut);
    } else if (site.kind == DirectionKind::Span) {
        contracts::put(out.inherent, direction, site.const_elements ? Dir::In : Dir::InOut);
    }

    return out;
}

std::expected<contracts::FactSet, std::string> parse_direction_facts(std::string_view text) {
    static const contracts::Engine engine = *contracts::Engine::make(direction_schema());
    return engine.parse_facts(text);
}

DirectionResolver::DirectionResolver(contracts::Client client) : client_(std::move(client)) {}
DirectionResolver::DirectionResolver(DirectionResolver &&) noexcept = default;
DirectionResolver &DirectionResolver::operator=(DirectionResolver &&) noexcept = default;
DirectionResolver::~DirectionResolver() = default;

std::expected<DirectionResolver, std::string>
DirectionResolver::make(const std::vector<std::string> &facts,
            const std::vector<std::string> &rules, RuleProfile profile) {
    auto client = contracts::Client::make(
        direction_schema(), {facts, rules, "frontend.cxx.direction_rules", profile},
        conventions());
    if (!client) {
        return std::unexpected(client.error());
    }

    return DirectionResolver(std::move(*client));
}

std::expected<DirectionResolver::Decision, std::string>
DirectionResolver::resolve(const DirectionSite &site, const contracts::FactSet &stated) {
    auto resolved = client_.resolve(direction_engine_site(site), stated,
                    {site.declaration, site.parameter, ""});
    if (!resolved) {
        return std::unexpected(resolved.error());
    }

    Decision out;
    out.direction = contracts::get(resolved->effective, direction).value_or(Dir::In);
    if (const auto origin = resolved->origins.find(std::string(direction.name));
        origin != resolved->origins.end()) {
        out.stated_by = contracts::stated_by(origin->second);
    }

    return out;
}

std::vector<std::string> DirectionResolver::unused() const { return client_.unused(); }

} // namespace xport
