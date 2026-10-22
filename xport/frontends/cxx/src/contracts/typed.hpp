#ifndef XPORT_CONTRACTS_TYPED_HPP
#define XPORT_CONTRACTS_TYPED_HPP

#include <algorithm>
#include <any>
#include <concepts>
#include <cstddef>
#include <expected>
#include <functional>
#include <iterator>
#include <optional>
#include <string>
#include <string_view>
#include <type_traits>
#include <utility>
#include <vector>

#include "contracts/engine.hpp"

namespace xport::contracts {

template <class E> struct Named {
    E value;
    std::string_view label;
};

template <class E> struct Vocabulary;

template <class E>
concept HasVocabulary = std::is_enum_v<E> && requires { Vocabulary<E>::names; };

template <class E> constexpr bool vocabulary_is_dense() {
    constexpr auto &names = Vocabulary<E>::names;
    if (std::size(names) != static_cast<size_t>(Vocabulary<E>::last) + 1) {
        return false;
    }

    for (size_t i = 0; i < std::size(names); i++) {
        if (static_cast<size_t>(names[i].value) != i) {
            return false;
        }
    }

    return true;
}

template <HasVocabulary E> constexpr std::string_view label_of(E value) {
    static_assert(vocabulary_is_dense<E>(),
              "the vocabulary must list every enumerator once, in declaration order");
    return Vocabulary<E>::names[static_cast<size_t>(value)].label;
}

template <HasVocabulary E> constexpr std::optional<E> enum_of(std::string_view label) {
    for (const Named<E> &entry : Vocabulary<E>::names) {
        if (entry.label == label) {
            return entry.value;
        }
    }

    return std::nullopt;
}

template <HasVocabulary E> std::vector<std::string> tags_of() {
    std::vector<std::string> out;
    for (const Named<E> &entry : Vocabulary<E>::names) {
        out.emplace_back(entry.label);
    }

    return out;
}

template <HasVocabulary E> std::vector<E> values_of() {
    std::vector<E> out;
    for (const Named<E> &entry : Vocabulary<E>::names) {
        out.push_back(entry.value);
    }

    return out;
}

template <HasVocabulary E> std::vector<Choice> choices_of() {
    std::vector<Choice> out;
    for (const Named<E> &entry : Vocabulary<E>::names) {
        out.push_back({std::string(entry.label), Value{std::string(entry.label)}});
    }

    return out;
}

template <class T> struct Key {
    std::string_view name;
    operator std::string() const { return std::string(name); }
};

template <class T>
concept FactValue = std::same_as<T, bool> || std::same_as<T, std::string> || HasVocabulary<T>;

inline const Value *find_value(const FactSet &facts, std::string_view name) {
    const auto found = facts.find(std::string(name));
    return found == facts.end() ? nullptr : &found->second;
}

template <FactValue T> std::optional<T> get(const FactSet &facts, Key<T> key) {
    const Value *value = find_value(facts, key.name);
    if (value == nullptr) {
        return std::nullopt;
    }

    if constexpr (std::same_as<T, bool>) {
        const bool *flag = std::get_if<bool>(value);
        return flag == nullptr ? std::nullopt : std::optional<T>{*flag};
    } else {
        const std::string *text = std::get_if<std::string>(value);
        if (text == nullptr) {
            return std::nullopt;
        }

        if constexpr (std::same_as<T, std::string>) {
            return *text;
        } else {
            return enum_of<T>(*text);
        }
    }
}

template <FactValue T> Value to_value(const T &value) {
    if constexpr (std::same_as<T, bool> || std::same_as<T, std::string>) {
        return Value{value};
    } else {
        return Value{std::string(label_of(value))};
    }
}

template <FactValue T> void put(FactSet &facts, Key<T> key, const std::type_identity_t<T> &value) {
    facts[std::string(key.name)] = to_value<T>(value);
}

template <FactValue T>
void put_evidence(Site &site, Key<T> key, const std::type_identity_t<T> &value,
          std::string source) {
    site.evidence[std::string(key.name)] = Stated{to_value<T>(value), std::move(source)};
}

template <class S> struct FactSpec {
    std::vector<std::string> depends_on = {};
    bool rules_may_set = true; // false: only an explicit source states it
    bool free_text = false;
    std::vector<std::string> tags = {};
    std::string expected = {}; // what to say when a value is refused
    std::function<std::expected<Value, std::string>(std::string_view)> parse = nullptr;
    std::function<bool(const S &)> asked = nullptr;
    std::function<bool(const S &, const FactSet &)> required = nullptr;
    std::function<std::string(const S &)> missing = nullptr;
};

template <class S> class SchemaBuilder {
public:
    using Check =
        std::function<std::optional<std::string>(const S &, const FactSet &, const Origins &)>;

    explicit SchemaBuilder(std::string noun) { schema_.noun = std::move(noun); }

    template <class Read> SchemaBuilder &flag(std::string name, Read read) {
        return add_field(std::move(name), ValueType::Bool, {}, [read](const S &s) {
            return Value{static_cast<bool>(std::invoke(read, s))};
        });
    }

    template <class Read> SchemaBuilder &text(std::string name, Read read) {
        return add_field(std::move(name), ValueType::Text, {}, [read](const S &s) {
            return Value{std::string(std::invoke(read, s))};
        });
    }

    template <class Read> SchemaBuilder &choice(std::string name, Read read) {
        using E = std::decay_t<std::invoke_result_t<Read &, const S &>>;
        return add_field(std::move(name), ValueType::Choice, choices_of<E>(),
                 [read](const S &s) { return to_value<E>(std::invoke(read, s)); });
    }

    SchemaBuilder &choice(std::string name, std::vector<Choice> choices,
                  std::function<Value(const S &)> read) {
        return add_field(std::move(name), ValueType::Choice, std::move(choices),
                 std::move(read));
    }

    template <FactValue T> SchemaBuilder &fact(Key<T> key, FactSpec<S> spec = {}) {
        FactDef def;
        def.name = std::string(key.name);
        if constexpr (std::same_as<T, bool>) {
            def.type = ValueType::Bool;
        } else if constexpr (std::same_as<T, std::string>) {
            def.type = spec.free_text ? ValueType::Text : ValueType::Choice;
            def.tags = std::move(spec.tags);
        } else {
            def.tags = tags_of<T>();
        }

        def.expected = std::move(spec.expected);
        def.depends_on = std::move(spec.depends_on);
        def.rules_may_set = spec.rules_may_set;
        def.parse = std::move(spec.parse);
        if (spec.asked) {
            def.asked = [asked = std::move(spec.asked)](const Site &site) {
                return asked(client_of(site));
            };
        }

        if (spec.required) {
            def.required = [required = std::move(spec.required)](const Site &site,
                                         const FactSet &facts) {
                return required(client_of(site), facts);
            };
        }

        if (spec.missing) {
            def.missing = [missing = std::move(spec.missing)](const Site &site) {
                return missing(client_of(site));
            };
        }

        schema_.facts.push_back(std::move(def));
        return *this;
    }

    SchemaBuilder &constraint(std::string name, Check check) {
        schema_.constraints.push_back(
            {std::move(name),
             [check = std::move(check)](const Site &site, const FactSet &facts,
                        const Origins &origins) {
                 return check(client_of(site), facts, origins);
             }});
        return *this;
    }

    Schema schema() const { return schema_; }

    Site site(const S &value, std::string where, std::vector<std::string> scope = {}) const {
        Site out;
        out.where = std::move(where);
        out.scope = std::move(scope);
        out.client = &value;
        for (const Reader &reader : readers_) {
            out.fields[reader.name] = reader.read(value);
        }

        return out;
    }

private:
    struct Reader {
        std::string name;
        std::function<Value(const S &)> read;
    };

    static const S &client_of(const Site &site) {
        return *std::any_cast<const S *>(site.client);
    }

    SchemaBuilder &add_field(std::string name, ValueType type, std::vector<Choice> choices,
                 std::function<Value(const S &)> read) {
        schema_.fields.push_back({name, type, std::move(choices)});
        readers_.push_back({std::move(name), std::move(read)});
        return *this;
    }

    Schema schema_;
    std::vector<Reader> readers_;
};

} // namespace xport::contracts

#endif
