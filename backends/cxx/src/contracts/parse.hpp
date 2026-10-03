#ifndef XPORT_CONTRACTS_PARSE_HPP
#define XPORT_CONTRACTS_PARSE_HPP

#include "contracts/engine.hpp"

#include <expected>
#include <memory>
#include <set>
#include <string>
#include <string_view>
#include <unordered_map>
#include <vector>

namespace xport::contracts {

std::string join(const std::vector<std::string> &parts, const std::string &separator);
std::string_view trim(std::string_view s);
std::vector<std::string_view> split(std::string_view s, char separator);

constexpr const char *resolved_prefix = "resolved.";

const FactDef *find_fact(const Schema &schema, std::string_view name);

struct Node {
    enum class Kind { And, Or, Not, Bool, Eq, Ne, In, Namespace } kind = Kind::Bool;
    std::string field;
    std::vector<Value> values;
    std::shared_ptr<Node> left, right;
};

using FieldTable = std::unordered_map<std::string, FieldDef>;

struct Predicate {
    std::shared_ptr<Node> root;
    size_t atoms = 0;	     // how many comparisons it makes: its specificity
    std::set<std::string> reads; // the `resolved.` facts it reads
};

std::expected<Predicate, std::string> parse_predicate(const std::string &source,
                              const FieldTable &fields);

std::expected<FactSet, std::string> parse_fact_list(const Schema &schema, std::string_view text);

struct ParsedRule {
    std::string name;
    std::shared_ptr<Node> when;
    FactSet facts;
    size_t specificity = 0;
    std::set<std::string> reads;
};

std::expected<ParsedRule, std::string> parse_rule(const Schema &schema, const FieldTable &fields,
                          const std::string &entry);

struct RuleEntry {
    enum class Kind { Add, Delete } kind = Kind::Add;
    std::string text; // Add: the whole rule
    std::string name; // the rule's name, or the one to delete
};

RuleEntry parse_rule_entry(std::string_view raw);

std::expected<std::vector<Entry>, std::string>
parse_entry_list(const Schema &schema, const std::vector<std::string> &entries);

} // namespace xport::contracts

#endif
