#include "contracts/parse.hpp"

#include <algorithm>
#include <cctype>

namespace xport::contracts {

std::string join(const std::vector<std::string> &parts, const std::string &separator) {
    std::string out;
    for (size_t i = 0; i < parts.size(); i++) {
        out += (i > 0 ? separator : "") + parts[i];
    }

    return out;
}

std::string_view trim(std::string_view s) {
    while (!s.empty() && (s.front() == ' ' || s.front() == '\t')) {
        s.remove_prefix(1);
    }
    while (!s.empty() && (s.back() == ' ' || s.back() == '\t')) {
        s.remove_suffix(1);
    }

    return s;
}

std::vector<std::string_view> split(std::string_view s, char separator) {
    std::vector<std::string_view> out;
    size_t start = 0;
    for (;;) {
        const size_t at = s.find(separator, start);
        out.push_back(
            trim(s.substr(start, at == std::string_view::npos ? at : at - start)));
        if (at == std::string_view::npos) {
            return out;
        }

        start = at + 1;
    }
}

const FactDef *find_fact(const Schema &schema, std::string_view name) {
    for (const FactDef &def : schema.facts) {
        if (def.name == name) {
            return &def;
        }
    }

    return nullptr;
}

namespace {

class Parser {
    struct Token {
        enum class Kind { Word, Text, Punct, End } kind;
        std::string text;
    };

    const FieldTable &fields_;
    std::vector<Token> tokens_;
    size_t at_ = 0;
    std::string error_;

public:
    size_t atoms = 0;
    std::set<std::string> reads; // the `resolved.` facts the predicate reads

    Parser(const std::string &source, const FieldTable &fields) : fields_(fields) {
        size_t i = 0;
        while (i < source.size()) {
            const char c = source[i];
            if (std::isspace(static_cast<unsigned char>(c))) {
                i++;
            } else if (c == '\'') {
                const size_t end = source.find('\'', i + 1);
                if (end == std::string::npos) {
                    error_ = "an unterminated string";
                    return;
                }

                tokens_.push_back(
                    {Token::Kind::Text, source.substr(i + 1, end - i - 1)});
                i = end + 1;
            } else if (std::isalnum(static_cast<unsigned char>(c)) || c == '_' ||
                   c == '.') {
                size_t end = i;
                while (end < source.size() &&
                       (std::isalnum(static_cast<unsigned char>(source[end])) ||
                    source[end] == '_' || source[end] == '.')) {
                    end++;
                }

                tokens_.push_back({Token::Kind::Word, source.substr(i, end - i)});
                i = end;
            } else if ((c == '=' || c == '!') && i + 1 < source.size() &&
                   source[i + 1] == '=') {
                tokens_.push_back({Token::Kind::Punct, source.substr(i, 2)});
                i += 2;
            } else if (c == '(' || c == ')' || c == '[' || c == ']' || c == ',') {
                tokens_.push_back({Token::Kind::Punct, std::string(1, c)});
                i++;
            } else {
                error_ = std::string("unexpected '") + c + "'";
                return;
            }
        }

        tokens_.push_back({Token::Kind::End, ""});
    }

    std::expected<std::shared_ptr<Node>, std::string> parse() {
        if (!error_.empty()) {
            return std::unexpected(error_);
        }

        auto node = parse_or();
        if (node && peek().kind != Token::Kind::End) {
            return std::unexpected("unexpected '" + peek().text + "'");
        }

        return node;
    }

private:
    using Result = std::expected<std::shared_ptr<Node>, std::string>;

    const Token &peek() const { return tokens_[at_]; }

    bool word(const char *w) const {
        return peek().kind == Token::Kind::Word && peek().text == w;
    }

    bool punct(const char *p) const {
        return peek().kind == Token::Kind::Punct && peek().text == p;
    }

    Result binary(Node::Kind kind, Result (Parser::*next)(), const char *keyword) {
        auto left = (this->*next)();
        while (left && word(keyword)) {
            at_++;

            auto right = (this->*next)();
            if (!right) {
                return right;
            }

            auto node = std::make_shared<Node>();
            node->kind = kind;
            node->left = *left;
            node->right = *right;
            left = node;
        }

        return left;
    }

    Result parse_or() { return binary(Node::Kind::Or, &Parser::parse_and, "or"); }
    Result parse_and() { return binary(Node::Kind::And, &Parser::parse_not, "and"); }

    Result parse_not() {
        if (word("not")) {
            at_++;
            auto operand = parse_not();
            if (!operand) {
                return operand;
            }

            auto node = std::make_shared<Node>();
            node->kind = Node::Kind::Not;
            node->left = *operand;

            return node;
        }

        return parse_atom();
    }

    std::expected<std::string, std::string> text() {
        if (peek().kind != Token::Kind::Text) {
            return std::unexpected("expected a quoted string, found '" + peek().text +
                           "'");
        }

        return tokens_[at_++].text;
    }

    Result parse_atom() {
        if (punct("(")) {
            at_++;
            auto inner = parse_or();
            if (!inner) {
                return inner;
            }

            if (!punct(")")) {
                return std::unexpected("expected ')'");
            }

            at_++;
            return inner;
        }

        if (peek().kind != Token::Kind::Word) {
            return std::unexpected("expected a field, found '" + peek().text + "'");
        }

        atoms++;
        auto node = std::make_shared<Node>();
        const std::string name = tokens_[at_++].text;
        if (name == "in_namespace") {
            if (!punct("(")) {
                return std::unexpected("in_namespace needs ('scope')");
            }

            at_++;
            auto scope = text();
            if (!scope) {
                return std::unexpected(scope.error());
            }

            if (!punct(")")) {
                return std::unexpected("expected ')'");
            }

            at_++;
            node->kind = Node::Kind::Namespace;
            node->values = {Value{*scope}};
            return node;
        }

        const auto found = fields_.find(name);
        if (found == fields_.end()) {
            std::vector<std::string> known;
            for (const auto &[field_name, field] : fields_) {
                (void)field;
                known.push_back(field_name);
            }

            std::ranges::sort(known);

            return std::unexpected("unknown field '" + name + "' (the fields are " +
                           join(known, ", ") + ", and in_namespace('...'))");
        }

        const FieldDef &field = found->second;
        node->field = name;
        if (name.starts_with(resolved_prefix)) {
            reads.insert(name.substr(std::string_view(resolved_prefix).size()));
        }

        if (field.type == ValueType::Bool) {
            if (punct("==") || punct("!=") || word("in")) {
                return std::unexpected("'" + name +
                               "' is true or false, not compared");
            }

            node->kind = Node::Kind::Bool;
            return node;
        }

        auto field_value = [&]() -> std::expected<Value, std::string> {
            auto value = text();
            if (!value) {
                return std::unexpected(value.error());
            }

            if (field.choices.empty()) {
                return Value{std::move(*value)};
            }

            std::vector<std::string> names;
            for (const Choice &choice : field.choices) {
                if (*value == choice.label) {
                    return choice.value;
                }

                names.push_back(choice.label);
            }

            return std::unexpected("'" + *value + "' is not a value of " + name + " (" +
                           join(names, ", ") + ")");
        };

        if (punct("==") || punct("!=")) {
            node->kind = punct("==") ? Node::Kind::Eq : Node::Kind::Ne;
            at_++;
            auto value = field_value();
            if (!value) {
                return std::unexpected(value.error());
            }

            node->values = {*value};
            return node;
        }

        if (word("in")) {
            at_++;
            if (!punct("[")) {
                return std::unexpected("expected '[' after in");
            }

            at_++;
            node->kind = Node::Kind::In;
            while (!punct("]")) {
                auto value = field_value();
                if (!value) {
                    return std::unexpected(value.error());
                }

                node->values.push_back(*value);
                if (punct(",")) {
                    at_++;
                } else if (!punct("]")) {
                    return std::unexpected("expected ',' or ']'");
                }
            }

            at_++;
            return node;
        }

        return std::unexpected("'" + name + "' needs == , != or in [...]");
    }
};

} // namespace

std::expected<Predicate, std::string> parse_predicate(const std::string &source,
                              const FieldTable &fields) {
    Parser parser(source, fields);
    auto root = parser.parse();
    if (!root) {
        return std::unexpected(root.error());
    }

    return Predicate{std::move(*root), parser.atoms, std::move(parser.reads)};
}

namespace {

std::expected<Value, std::string> parse_value(const Schema &schema, const FactDef &def,
                          std::string_view key, std::string_view text) {
    const auto refuse = [&](const std::string &expected) {
        return std::unexpected(schema.noun + " fact '" + std::string(key) + "' is '" +
                       std::string(text) + "', expected " + expected);
    };

    if (def.parse) {
        auto value = def.parse(text);
        if (!value) {
            return refuse(value.error());
        }

        return *value;
    }

    switch (def.type) {
    case ValueType::Bool:
        if (text != "true" && text != "false") {
            return refuse("true or false");
        }

        return Value{text == "true"};
    case ValueType::Choice:
        if (std::ranges::find(def.tags, std::string(text)) == def.tags.end()) {
            return refuse(def.expected.empty() ? join(def.tags, ", ") : def.expected);
        }

        return Value{std::string(text)};
    case ValueType::Text:
        return Value{std::string(text)};
    }

    return refuse("a value");
}

} // namespace

std::expected<FactSet, std::string> parse_fact_list(const Schema &schema, std::string_view text) {
    FactSet facts;
    if (trim(text).empty()) {
        return facts;
    }

    for (std::string_view item : split(text, ',')) {
        const size_t colon = item.find(':');
        if (colon == std::string_view::npos) {
            return std::unexpected(schema.noun + " fact '" + std::string(item) +
                           "' is not KEY:VALUE");
        }

        const std::string_view key = trim(item.substr(0, colon)),
                       value = trim(item.substr(colon + 1));
        const FactDef *def = find_fact(schema, key);
        if (def == nullptr) {
            return std::unexpected("unknown " + schema.noun + " fact '" +
                           std::string(key) + "'");
        }

        auto parsed = parse_value(schema, *def, key, value);
        if (!parsed) {
            return std::unexpected(parsed.error());
        }

        facts[def->name] = *parsed;
    }

    return facts;
}

std::expected<ParsedRule, std::string> parse_rule(const Schema &schema, const FieldTable &fields,
                          const std::string &entry) {
    const size_t colon = entry.find(':');
    const size_t arrow = entry.find("=>");
    if (colon == std::string::npos || arrow == std::string::npos || arrow < colon) {
        return std::unexpected("rule '" + entry + "' is not NAME: WHEN => FACTS");
    }

    ParsedRule rule;
    rule.name = std::string(trim(std::string_view(entry).substr(0, colon)));
    if (rule.name.empty()) {
        return std::unexpected("rule '" + entry + "' has no name");
    }

    auto when = parse_predicate(entry.substr(colon + 1, arrow - colon - 1), fields);
    if (!when) {
        return std::unexpected("rule '" + rule.name + "': " + when.error());
    }

    auto facts = parse_fact_list(schema, std::string_view(entry).substr(arrow + 2));
    if (!facts) {
        return std::unexpected("rule '" + rule.name + "': " + facts.error());
    }

    if (facts->empty()) {
        return std::unexpected("rule '" + rule.name + "': it states no fact");
    }

    for (const auto &[name, value] : *facts) {
        (void)value;
        if (!find_fact(schema, name)->rules_may_set) {
            return std::unexpected("rule '" + rule.name + "': " + name +
                           " cannot be set by a rule");
        }
    }

    rule.when = std::move(when->root);
    rule.facts = std::move(*facts);
    rule.specificity = when->atoms;
    rule.reads = std::move(when->reads);
    return rule;
}

RuleEntry parse_rule_entry(std::string_view raw) {
    const std::string_view entry = trim(raw);
    if (entry.starts_with('-')) {
        return {RuleEntry::Kind::Delete, std::string(entry),
            std::string(trim(entry.substr(1)))};
    }

    return {RuleEntry::Kind::Add, std::string(entry),
        std::string(trim(entry.substr(0, entry.find(':'))))};
}

std::expected<std::vector<Entry>, std::string>
parse_entry_list(const Schema &schema, const std::vector<std::string> &entries) {
    const std::string &noun = schema.noun;
    std::vector<Entry> out;
    for (const std::string &entry : entries) {
        const size_t equals = entry.find('=');
        if (equals == std::string::npos) {
            return std::unexpected(noun + " contract '" + entry + "' needs '=FACTS'");
        }

        const auto target = split(std::string_view(entry).substr(0, equals), '#');
        if (target.size() < 2 || target.size() > 3 || target[0].empty() ||
            target[1].empty()) {
            return std::unexpected(noun + " contract '" + entry +
                           "' is not DECLARATION#PARAMETER[#PATH]=FACTS");
        }

        auto facts = parse_fact_list(schema, std::string_view(entry).substr(equals + 1));
        if (!facts) {
            return std::unexpected(noun + " contract '" + entry +
                           "': " + facts.error());
        }

        out.push_back({std::string(target[0]), std::string(target[1]),
                   target.size() == 3 ? std::string(target[2]) : std::string(),
                   std::move(*facts)});
    }

    return out;
}

} // namespace xport::contracts
