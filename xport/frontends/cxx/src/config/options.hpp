#ifndef XPORT_OPTIONS_HPP
#define XPORT_OPTIONS_HPP

#include <expected>
#include <optional>
#include <string>
#include <vector>

#include "config/directives.hpp"
#include "pointer/contract.hpp"

namespace xport {

enum class ExceptionNames { Hardcoded, PreferHardcoded, PreferRtti, Rtti };

struct ValueProjection {
    std::string owner;
    std::string extract;
    std::optional<std::string> reconstruct;
};

struct Instantiation {
    std::string concrete;
    std::string name;
    bool function_template = false;
};

struct Options {
    std::string library;
    bool header_mode = true;
    bool allow_partial = false;
    std::string input; // the header, or the compile_commands.json path
    std::vector<std::string> flags;
    std::vector<std::string> include_roots; // absolute
    std::vector<std::string> exclude_namespaces;
    ExceptionNames exception_names = ExceptionNames::PreferHardcoded;
    std::string gad_out;
    std::vector<std::string> identity_types, value_types;
    std::vector<Instantiation> instantiations;
    std::vector<DirectiveRule> directives;
    std::vector<ValueProjection> value_projections;
    std::vector<std::string> pointer_facts; // DECLARATION#PARAMETER[#PATH]=FACTS
    std::vector<std::string>
        pointer_rules; // NAME: WHEN => FACTS, with WHEN matching a pointer site
    RuleProfile profile = RuleProfile::Modern; // the built-in rules of every contract client
    std::vector<std::string> direction_facts, direction_rules, exception_facts, exception_rules,
        consume_facts, consume_rules; // DECLARATION#PARAMETER=FACTS and NAME: WHEN => FACTS
    std::vector<std::string> ownership_facts; // DECLARATION#return=FACTS
    std::vector<std::string> ownership_rules; // NAME: WHEN => FACTS
    std::vector<std::string> callback_facts;  // DECLARATION#PARAMETER[#PATH]=invocation:...
};

std::expected<Options, std::string> options_from_config(std::string_view cbor);

} // namespace xport

#endif
