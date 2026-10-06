#include "exception/contract.hpp"

#include "api/vocabulary.hpp"
#include "contracts/typed.hpp"

namespace xport {

namespace {

const contracts::SchemaBuilder<ExceptionSite> &binding() {
    static const auto builder = [] {
        contracts::SchemaBuilder<ExceptionSite> out("exception");
        out.choice("function.kind", &ExceptionSite::function)
            .flag("evidence.noexcept", &ExceptionSite::noexcept_declared)
            .text("declaration", &ExceptionSite::declaration)
            .fact(exception_facts::reporting, {.expected = "exceptions or status"});
        return out;
    }();
    return builder;
}

const std::vector<std::string> &conventions() {
    static const std::vector<std::string> rules = {
        "modern/translate-exceptions: not evidence.noexcept => reporting:exceptions",
    };
    return rules;
}

} // namespace

const contracts::Schema &exception_schema() {
    static const contracts::Schema schema = binding().schema();
    return schema;
}

std::expected<contracts::FactSet, std::string> parse_exception_facts(std::string_view text) {
    static const contracts::Engine engine = *contracts::Engine::make(exception_schema());
    return engine.parse_facts(text);
}

ExceptionResolver::ExceptionResolver(contracts::Client client) : client_(std::move(client)) {}
ExceptionResolver::ExceptionResolver(ExceptionResolver &&) noexcept = default;
ExceptionResolver &ExceptionResolver::operator=(ExceptionResolver &&) noexcept = default;
ExceptionResolver::~ExceptionResolver() = default;

std::expected<ExceptionResolver, std::string>
ExceptionResolver::make(const std::vector<std::string> &facts,
            const std::vector<std::string> &rules, RuleProfile profile) {
    auto client = contracts::Client::make(
        exception_schema(), {facts, rules, "frontend.cxx.exception_rules", profile},
        conventions());
    if (!client) {
        return std::unexpected(client.error());
    }

    return ExceptionResolver(std::move(*client));
}

std::expected<ExceptionResolver::Decision, std::string>
ExceptionResolver::status_only(const ExceptionSite &site, const contracts::FactSet &stated) {
    auto resolved = client_.resolve(binding().site(site, site.where, site.scope), stated,
                    {site.declaration, function_target, ""});
    if (!resolved) {
        return std::unexpected(resolved.error());
    }

    Decision out;
    out.status_only =
        contracts::get(resolved->effective, exception_facts::reporting) == Reporting::Status;
    if (const auto origin =
        resolved->origins.find(std::string(exception_facts::reporting.name));
        origin != resolved->origins.end()) {
        out.stated_by = contracts::stated_by(origin->second);
    }

    return out;
}

std::vector<std::string> ExceptionResolver::unused() const { return client_.unused(); }

} // namespace xport
