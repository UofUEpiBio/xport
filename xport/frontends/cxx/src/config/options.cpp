#include "config/options.hpp"

#include <cstdlib>

#include "config.hpp"

namespace xport {

static DirectiveKey directive_key(config::DirectiveKey key) {
    switch (key) {
    case config::DirectiveKey::Ignore:
        return DirectiveKey::Ignore;
    case config::DirectiveKey::Rename:
        return DirectiveKey::Rename;
    case config::DirectiveKey::Ownership:
        return DirectiveKey::Ownership;
    case config::DirectiveKey::Nullable:
        return DirectiveKey::Nullable;
    case config::DirectiveKey::Mutability:
        return DirectiveKey::Mutability;
    case config::DirectiveKey::Dir:
        return DirectiveKey::Dir;
    case config::DirectiveKey::Parent:
        return DirectiveKey::Parent;
    case config::DirectiveKey::Layout:
        return DirectiveKey::Layout;
    case config::DirectiveKey::Error:
        return DirectiveKey::Error;
    case config::DirectiveKey::Representation:
        return DirectiveKey::Representation;
    case config::DirectiveKey::Min:
        return DirectiveKey::Min;
    case config::DirectiveKey::Max:
        return DirectiveKey::Max;
    case config::DirectiveKey::OneOf:
        return DirectiveKey::OneOf;
    case config::DirectiveKey::NonEmpty:
        return DirectiveKey::NonEmpty;
    case config::DirectiveKey::Length:
        return DirectiveKey::Length;
    case config::DirectiveKey::Finite:
        return DirectiveKey::Finite;
    }

    std::abort();
}

std::expected<Options, std::string> options_from_config(std::string_view cbor) {
    auto graph = config::Graph::of_cbor(cbor);
    if (!graph) {
        std::string msg = "the Config document is invalid:";
        for (const std::string &e : graph.error()) {
            msg += "\n  " + e;
        }

        return std::unexpected(std::move(msg));
    }

    const config::Settings &settings = (*graph)[graph->root()];
    Options o;
    o.library = settings.library;
    if (const auto *header = std::get_if<config::Input::Header>(&settings.input.v)) {
        o.header_mode = true;
        o.input = header->_0;
    } else {
        o.header_mode = false;
        o.input = std::get<config::Input::CompileCommands>(settings.input.v)._0;
    }

    o.flags = settings.flags;
    o.include_roots = settings.include_roots;
    o.exclude_namespaces = settings.exclude_namespaces;
    const auto record_options = graph->all_record_options();
    if (record_options.size() > 1) {
        return std::unexpected("the Config document has multiple RecordOptions nodes");
    }

    if (!record_options.empty()) {
        const auto &records = (*graph)[record_options.front()];
        o.identity_types = records.identity_types;
        o.value_types = records.value_types;
        for (const auto &projection : records.value_projections) {
            o.value_projections.push_back(
                {projection.owner, projection.extract, projection.reconstruct});
        }
    }

    const auto contract_options = graph->all_contract_options();
    if (contract_options.size() > 1) {
        return std::unexpected("the Config document has multiple ContractOptions nodes");
    }

    if (!contract_options.empty()) {
        const auto &contracts = (*graph)[contract_options.front()];
        o.pointer_facts = contracts.pointer_facts;
        o.pointer_rules = contracts.pointer_rules;
        o.callback_facts = contracts.callback_facts;
        o.direction_facts = contracts.direction_facts;
        o.direction_rules = contracts.direction_rules;
        o.exception_facts = contracts.exception_facts;
        o.exception_rules = contracts.exception_rules;
        o.consume_facts = contracts.consume_facts;
        o.consume_rules = contracts.consume_rules;
        o.ownership_facts = contracts.ownership_facts;
        o.ownership_rules = contracts.ownership_rules;
        o.profile = contracts.profile == config::RuleProfile::None ? RuleProfile::None
                                       : RuleProfile::Modern;
    }

    for (const auto ref : graph->all_instantiation()) {
        const auto &entry = (*graph)[ref];
        o.instantiations.push_back({entry.template_, entry.name, entry.function_template});
    }

    for (const auto ref : graph->all_rule()) {
        const auto &entry = (*graph)[ref];
        DirectiveRule rule{entry.select, {}, entry.source};
        if (rule.select.empty() || entry.directives.empty()) {
            return std::unexpected(entry.source +
                           ": a rule needs a selector and directives");
        }

        for (const auto &d : entry.directives) {
            Directive directive{directive_key(d.key), d.target, d.value, d.items};
            if (auto valid = validate_directive(directive); !valid) {
                return std::unexpected(entry.source + ": " + valid.error());
            }

            rule.directives.push_back(std::move(directive));
        }

        o.directives.push_back(std::move(rule));
    }

    switch (settings.exception_names) {
    case config::ExceptionNames::Hardcoded:
        o.exception_names = ExceptionNames::Hardcoded;
        break;
    case config::ExceptionNames::PreferHardcoded:
        o.exception_names = ExceptionNames::PreferHardcoded;
        break;
    case config::ExceptionNames::PreferRtti:
        o.exception_names = ExceptionNames::PreferRtti;
        break;
    case config::ExceptionNames::Rtti:
        o.exception_names = ExceptionNames::Rtti;
        break;
    }

    return o;
}

} // namespace xport
