#ifndef XPORT_CONTRACTS_ENGINE_HPP
#define XPORT_CONTRACTS_ENGINE_HPP

#include <any>
#include <expected>
#include <functional>
#include <memory>
#include <optional>
#include <set>
#include <string>
#include <string_view>
#include <unordered_map>
#include <variant>
#include <vector>

namespace xport {

enum class RuleProfile {
    Modern, // Use the built-in conventions.
    None,	// Resolve with only explicit facts, evidence and project rules.
};

} // namespace xport

namespace xport::contracts {

using Value = std::variant<std::monostate, bool, std::string>;
using FactSet = std::unordered_map<std::string, Value>;

enum class ValueType {
    Bool,	// true or false
    Choice, // one of a closed set of tags; a tag may carry a payload after ':' (count:4)
    Text,	// free text
};

struct Choice {
    std::string label;
    Value value;
};

struct FieldDef {
    std::string name;
    ValueType type = ValueType::Bool;
    std::vector<Choice> choices; // Choice fields
};

struct Site;

struct FactDef {
    std::string name;
    ValueType type = ValueType::Choice;
    std::vector<std::string> tags; // Choice: the accepted tags
    std::string expected; // what to say when a value is refused: "call, object or program"
    std::vector<std::string> depends_on;
    bool rules_may_set = true; // false: only an explicit source states it
    std::function<std::expected<Value, std::string>(std::string_view)> parse;
    std::function<bool(const Site &)> asked;
    std::function<bool(const Site &, const FactSet &)> required;
    std::function<std::string(const Site &)> missing;
};

struct Origin;
using Origins = std::unordered_map<std::string, Origin>;

struct ConstraintDef {
    std::string name;
    std::function<std::optional<std::string>(const Site &, const FactSet &, const Origins &)>
        check;
};

struct Schema {
    std::string noun; // "pointer": names the contract in diagnostics
    std::vector<FieldDef> fields;
    std::vector<FactDef> facts; // in declared order, which breaks ties between dependencies
    std::vector<ConstraintDef> constraints;
};

struct Stated {
    Value value;
    std::string source;
};

struct Site {
    std::string where;		// "parameter 'x', element": the signature location
    std::vector<std::string> scope; // enclosing namespaces and classes, for in_namespace('...')
    std::unordered_map<std::string, Value> fields;
    FactSet inherent;				  // facts the C++ type establishes
    std::unordered_map<std::string, Stated> evidence; // facts the AST evidence states
    std::any client; // the client's own description of the site, for its constraints
};

struct Layer {
    std::string source;
    FactSet facts;
};

enum class Tier { Project, Profile };

struct Origin {
    enum class Kind { Explicit, Evidence, ProjectRule, ProfileRule } kind = Kind::Explicit;
    std::string source; // the layer, the evidence description, or the rule's name
};

struct Resolution {
    FactSet facts;	   // what the sources, evidence and rules stated
    FactSet effective; // facts plus what the C++ type establishes
    Origins origins;
    std::vector<std::string> reasons; // "extent from rule NAME", in resolution order
    bool project_rule = false;	  // a project rule supplied a fact
};

struct Request {
    std::optional<std::set<std::string>> only;
    bool validate = true;
};

class Engine {
public:
    static std::expected<Engine, std::string> make(Schema schema);
    Engine(Engine &&) noexcept;
    Engine &operator=(Engine &&) noexcept;
    ~Engine();

    std::expected<void, std::string> add_rules(Tier tier,
                           const std::vector<std::string> &rules);

    std::expected<void, std::string> load_rules(RuleProfile profile,
                            const std::vector<std::string> &conventions,
                            const std::vector<std::string> &entries);

    std::expected<FactSet, std::string> parse_facts(std::string_view text) const;

    std::expected<Resolution, std::string>
    resolve(const Site &site, const std::vector<Layer> &layers, const Request &request = {});

    std::vector<std::string> unused_rules() const;
    const Schema &schema() const;
    const std::vector<std::string> &order() const;

private:
    struct Impl;
    explicit Engine(std::unique_ptr<Impl> impl);
    std::unique_ptr<Impl> impl_;
};

std::string stated_by(const Origin &origin);

std::string tag_of(std::string_view text);

struct Entry {
    std::string declaration, parameter, path;
    FactSet facts;
};

std::expected<std::vector<Entry>, std::string>
parse_entries(const Engine &engine, const std::vector<std::string> &entries);

class EntryTable {
public:
    EntryTable() = default;
    explicit EntryTable(std::vector<Entry> entries)
        : entries_(std::move(entries)), used_(entries_.size(), false) {}
    FactSet lookup(const std::string &declaration, const std::string &parameter,
               const std::string &path, bool &any);
    std::vector<std::string> unused(const std::string &noun) const;

private:
    std::vector<Entry> entries_;
    std::vector<bool> used_;
};

struct Target {
    std::string declaration, parameter, path;
};

class Client {
public:
    struct Settings {
        std::vector<std::string> facts; // DECLARATION#PARAMETER[#PATH]=FACTS
        std::vector<std::string> rules; // NAME: WHEN => FACTS
        std::string rules_key;		// the setting the rules came from, for diagnostics
        RuleProfile profile = RuleProfile::Modern;
    };
    static std::expected<Client, std::string> make(Schema schema, const Settings &settings,
                               const std::vector<std::string> &conventions);
    Client(Client &&) noexcept;
    Client &operator=(Client &&) noexcept;
    ~Client();

    std::expected<Resolution, std::string> resolve(const Site &site, const FactSet &stated,
                               const Target &target,
                               const Request &request = {});

    std::vector<std::string> unused() const;

private:
    struct Impl;
    explicit Client(std::unique_ptr<Impl> impl);
    std::unique_ptr<Impl> impl_;
};

void overlay(FactSet &base, const FactSet &stronger);

} // namespace xport::contracts

#endif
