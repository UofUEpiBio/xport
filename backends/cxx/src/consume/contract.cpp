#include "consume/contract.hpp"

#include "api/form.hpp"
#include "api/vocabulary.hpp"

namespace xport {

namespace {

using contracts::FactSet;

constexpr contracts::Key<Transfer> transfer_fact{"transfer"};
constexpr contracts::Key<bool> writable_fact{"writable"};
constexpr contracts::Key<bool> nullable_fact{"nullable"};

Transfer native_transfer(const ConsumeSite &site) {
    switch (traits_of(site.form).own) {
    case Own::Owned:
        return site.form == Form::Value && site.copyable ? Transfer::Copy : Transfer::Move;
    case Own::Shared:
        return Transfer::Share;
    case Own::Weak:
        return Transfer::Observe;
    case Own::Borrowed:
        return Transfer::Borrow;
    }

    return Transfer::Borrow;
}

bool native_writable(const ConsumeSite &site) { return !traits_of(site.form).read_only; }

bool may_be_null(const ConsumeSite &site) { return traits_of(site.form).null_in_type; }

const contracts::SchemaBuilder<ConsumeSite> &binding() {
    static const auto builder = [] {
        contracts::SchemaBuilder<ConsumeSite> out("consume");
        out.choice("function.kind", &ConsumeSite::function)
            .choice("param.form", &ConsumeSite::form)
            .flag("param.copyable", &ConsumeSite::copyable)
            .text("declaration", &ConsumeSite::declaration);

        // The type settles these two; they are facts so that a source can state them and be
        // checked.
        out.fact(transfer_fact, {.rules_may_set = false});
        out.fact(writable_fact, {.rules_may_set = false});
        out.fact(
            nullable_fact,
            {.asked = [](const ConsumeSite &s) { return may_be_null(s); },
             .required = [](const ConsumeSite &s,
                    const FactSet &) { return may_be_null(s); },
             .missing =
             [](const ConsumeSite &) {
                 return std::string(
                     "missing consume fact 'nullable' (nullable:true or "
                     "nullable:false); add an entry to frontend.cxx.consume_facts "
                     "or "
                     "a consume rule, or set frontend.cxx.profile = \"modern\"");
             }});

        out.constraint(
            "transfer-matches-the-type",
            [](const ConsumeSite &site, const FactSet &facts,
               const contracts::Origins &) -> std::optional<std::string> {
                const auto stated = contracts::get(facts, transfer_fact);
                if (stated && *stated != native_transfer(site)) {
                    return "transfer:" + std::string(contracts::label_of(*stated)) +
                       " contradicts the parameter type, which is " +
                       std::string(contracts::label_of(native_transfer(site)));
                }
                return std::nullopt;
            });
        out.constraint("writable-matches-const-ness",
                   [](const ConsumeSite &site, const FactSet &facts,
                  const contracts::Origins &) -> std::optional<std::string> {
                       const auto stated = contracts::get(facts, writable_fact);
                       if (stated && *stated != native_writable(site)) {
                           return std::string("writable:") +
                              (native_writable(site) ? "false" : "true") +
                              " contradicts the parameter type: const-ness "
                              "settles mutability";
                       }
                       return std::nullopt;
                   });
        out.constraint(
            "only-a-pointer-like-form-is-nullable",
            [](const ConsumeSite &site, const FactSet &facts,
               const contracts::Origins &) -> std::optional<std::string> {
                if (contracts::get(facts, nullable_fact) == true &&
                !may_be_null(site)) {
                    return "nullable:true contradicts the parameter type: a "
                       "reference, a by-value class and a weak_ptr are "
                       "never null";
                }
                return std::nullopt;
            });
        return out;
    }();
    return builder;
}

const std::vector<std::string> &conventions() {
    static const std::vector<std::string> rules = {
        "modern/pointer-like-argument-nullable: param.form in ['pointer', 'const_pointer', "
        "'unique_ptr', 'shared_ptr'] => nullable:true",
    };
    return rules;
}

} // namespace

const contracts::Schema &consume_schema() {
    static const contracts::Schema schema = binding().schema();
    return schema;
}

contracts::Site consume_engine_site(const ConsumeSite &site) {
    contracts::Site out = binding().site(site, site.where, site.scope);
    contracts::put(out.inherent, transfer_fact, native_transfer(site));
    contracts::put(out.inherent, writable_fact, native_writable(site));
    if (!may_be_null(site)) {
        contracts::put(out.inherent, nullable_fact, false);
    }

    return out;
}

std::expected<contracts::FactSet, std::string> parse_consume_facts(std::string_view text) {
    static const contracts::Engine engine = *contracts::Engine::make(consume_schema());
    return engine.parse_facts(text);
}

ConsumeResolver::ConsumeResolver(contracts::Client client) : client_(std::move(client)) {}
ConsumeResolver::ConsumeResolver(ConsumeResolver &&) noexcept = default;
ConsumeResolver &ConsumeResolver::operator=(ConsumeResolver &&) noexcept = default;
ConsumeResolver::~ConsumeResolver() = default;

std::expected<ConsumeResolver, std::string>
ConsumeResolver::make(const std::vector<std::string> &facts, const std::vector<std::string> &rules,
              RuleProfile profile) {
    auto client = contracts::Client::make(
        consume_schema(), {facts, rules, "frontend.cxx.consume_rules", profile}, conventions());
    if (!client) {
        return std::unexpected(client.error());
    }

    return ConsumeResolver(std::move(*client));
}

std::expected<ConsumedArgument, std::string>
ConsumeResolver::resolve(const ConsumeSite &site, const ConsumeDirectives &directives) {
    FactSet stated;
    if (directives.ownership) {
        // `owned` is either way an owned argument gets taken: copied or moved out of the
        // handle.
        const Transfer native = native_transfer(site);
        const bool taken = native == Transfer::Copy || native == Transfer::Move;
        switch (*directives.ownership) {
        case Own::Owned:
            contracts::put(stated, transfer_fact, taken ? native : Transfer::Copy);
            break;
        case Own::Shared:
            contracts::put(stated, transfer_fact, Transfer::Share);
            break;
        case Own::Weak:
            contracts::put(stated, transfer_fact, Transfer::Observe);
            break;
        case Own::Borrowed:
            contracts::put(stated, transfer_fact, Transfer::Borrow);
            break;
        }
    }

    if (directives.nullable) {
        contracts::put(stated, nullable_fact, *directives.nullable);
    }

    if (directives.writable) {
        contracts::put(stated, writable_fact, *directives.writable);
    }

    auto resolved = client_.resolve(consume_engine_site(site), stated,
                    {site.declaration, site.parameter, ""});
    if (!resolved) {
        return std::unexpected(resolved.error());
    }

    ConsumedArgument out;
    switch (contracts::get(resolved->effective, transfer_fact).value_or(Transfer::Copy)) {
    case Transfer::Borrow:
        out.own = Own::Borrowed;
        break;
    case Transfer::Share:
        out.own = Own::Shared;
        break;
    case Transfer::Observe:
        out.own = Own::Weak;
        break;
    case Transfer::Copy:
    case Transfer::Move:
        out.own = Own::Owned;
        break;
    }

    out.writable = contracts::get(resolved->effective, writable_fact).value_or(false);
    out.nullable = contracts::get(resolved->effective, nullable_fact).value_or(false);
    if (const auto origin = resolved->origins.find(std::string(nullable_fact.name));
        origin != resolved->origins.end()) {
        out.nullable_by = contracts::stated_by(origin->second);
    }

    return out;
}

std::vector<std::string> ConsumeResolver::unused() const { return client_.unused(); }

} // namespace xport
