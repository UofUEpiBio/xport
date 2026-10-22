#include "config/directives.hpp"

#include "api/infer.hpp"
#include "api/signature.hpp"
#include "api/vocabulary.hpp"

#include <algorithm>
#include <array>
#include <cctype>
#include <charconv>
#include <cmath>
#include <cstdlib>
#include <iomanip>
#include <sstream>
#include <tuple>
#include <variant>

namespace xport {

namespace {

constexpr std::array names{
    "ignore", "rename",		"ownership", "dir", "nullable", "mutability", "parent", "layout",
    "error",  "representation", "min",	     "max", "one_of",	"non_empty",  "length", "finite"};

std::string_view trim(std::string_view s) {
    const auto first = s.find_first_not_of(" \t\r\n");
    return first == s.npos ? std::string_view()
                   : s.substr(first, s.find_last_not_of(" \t\r\n") - first + 1);
}

bool identifier(std::string_view s) {
    auto letter = [](unsigned char c) { return std::isalpha(c) || c == '_'; };
    return !s.empty() && letter(s.front()) && std::ranges::all_of(s, [&](unsigned char c) {
        return letter(c) || std::isdigit(c);
    });
}

// A wildcard can consume namespace separators. Keep only the most recent star
// for backtracking.
bool matches(std::string_view pattern, std::string_view name) {
    size_t p = 0, n = 0, star = pattern.npos, restart = 0;
    while (n < name.size()) {
        if (p < pattern.size() && (pattern[p] == '?' || pattern[p] == name[n])) {
            ++p;
            ++n;
        } else if (p < pattern.size() && pattern[p] == '*') {
            star = p++;
            restart = n;
        } else if (star != pattern.npos) {
            p = star + 1;
            n = ++restart;
        } else {
            return false;
        }
    }

    return std::ranges::all_of(pattern.substr(p), [](char c) { return c == '*'; });
}

template <class T> std::optional<T> integer(std::string_view text) {
    if (text.starts_with("+")) {
        text.remove_prefix(1);
    }

    if (text.empty()) {
        return std::nullopt;
    }

    T result{};
    const auto [end, error] = std::from_chars(text.data(), text.data() + text.size(), result);
    if (error == std::errc() && end == text.data() + text.size()) {
        return result;
    }

    return std::nullopt;
}

std::optional<double> real(const std::string &text) {
    if (text.empty() || text.find_first_not_of("0123456789+-.eE") != text.npos) {
        return std::nullopt;
    }

    char *end = nullptr;
    const double result = std::strtod(text.c_str(), &end);
    return end == text.c_str() + text.size() && std::isfinite(result) ? std::optional(result)
                                      : std::nullopt;
}

std::vector<std::string> length_bounds(std::string_view text) {
    const auto separator = text.find("..");
    auto low = integer<uint64_t>(trim(text.substr(0, separator)));
    auto high =
        separator == text.npos ? low : integer<uint64_t>(trim(text.substr(separator + 2)));
    if (!low || !high || *low > *high) {
        return {};
    }

    return {std::to_string(*low), std::to_string(*high)};
}

std::expected<std::vector<std::string>, std::string> one_of_items(std::string_view text) {
    std::istringstream input{std::string(text)};
    std::vector<std::string> items;
    while (true) {
        input >> std::ws;
        std::string value;
        if (input.peek() == '"') {
            if (!(input >> std::quoted(value))) {
                break;
            }

            input >> std::ws;
        } else {
            while (input.peek() != ',' && input.peek() != EOF) {
                value += static_cast<char>(input.get());
            }

            value = trim(value);
            if (value.empty()) {
                break;
            }
        }

        items.push_back(std::move(value));
        if (input.eof()) {
            return items;
        }

        if (input.get() != ',') {
            break;
        }
    }

    return std::unexpected(
        "one_of expects comma-separated values, with optional double quotes");
}

} // namespace

std::string_view directive_name(DirectiveKey key) { return names[static_cast<size_t>(key)]; }

std::expected<void, std::string> validate_directive(const Directive &d) {
    auto one_of = [&](std::initializer_list<std::string_view> values) {
        return std::ranges::contains(values, d.value);
    };
    const bool declaration = d.key == DirectiveKey::Ignore || d.key == DirectiveKey::Rename ||
                 d.key == DirectiveKey::Error ||
                 d.key == DirectiveKey::Representation;
    if (!d.target.empty() && (declaration || !identifier(d.target))) {
        return std::unexpected("invalid target for xport directive " +
                       std::string(directive_name(d.key)));
    }

    bool valid = false;
    switch (d.key) {
    case DirectiveKey::Ignore:
    case DirectiveKey::Nullable:
    case DirectiveKey::Finite:
    case DirectiveKey::NonEmpty:
        valid = one_of({"true", "false"});
        break;
    case DirectiveKey::Rename:
        valid = identifier(d.value);
        break;
    case DirectiveKey::Ownership:
        valid = contracts::enum_of<Own>(d.value).has_value();
        break;
    case DirectiveKey::Mutability:
        valid = one_of({"read-only", "writable"});
        break;
    case DirectiveKey::Dir:
        valid = contracts::enum_of<Dir>(d.value).has_value();
        break;
    case DirectiveKey::Parent:
        valid = identifier(d.value);
        break;
    case DirectiveKey::Layout:
        valid = one_of({"copy", "view"});
        break;
    case DirectiveKey::Error:
        valid = one_of({"infer", "status"});
        break;
    case DirectiveKey::Representation:
        valid = one_of({"value", "identity"});
        break;
    case DirectiveKey::Min:
    case DirectiveKey::Max:
        valid = real(d.value).has_value();
        break;
    case DirectiveKey::Length:
        valid = !length_bounds(d.value).empty();
        break;
    case DirectiveKey::OneOf:
        valid = !d.items.empty();
        break;
    }

    if (!valid || (d.key != DirectiveKey::OneOf && !d.items.empty())) {
        return std::unexpected("invalid value '" + d.value + "' for xport directive " +
                       std::string(directive_name(d.key)));
    }

    return {};
}

std::expected<Directive, std::string> parse_directive(std::string_view text) {
    const auto equals = text.find('=');
    const auto path = trim(text.substr(0, equals));
    const auto dot = path.find('.');
    const auto name = path.substr(0, dot);
    const auto key = std::ranges::find(names, name);
    if (key == names.end() || equals == text.npos ||
        (dot != path.npos && dot + 1 == path.size())) {
        return std::unexpected("invalid xport directive '" + std::string(text) + "'");
    }

    Directive result{static_cast<DirectiveKey>(key - names.begin()),
             dot == path.npos ? "" : std::string(path.substr(dot + 1)),
             std::string(trim(text.substr(equals + 1)))};
    if (result.key == DirectiveKey::OneOf) {
        auto items = one_of_items(result.value);
        if (!items) {
            return std::unexpected(items.error());
        }

        result.value.clear();
        result.items = std::move(*items);
    }

    if (auto valid = validate_directive(result); !valid) {
        return std::unexpected(valid.error());
    }

    return result;
}

std::expected<Directives, std::string>
resolve_directives(std::string_view name, const std::vector<Directive> &inlines,
           const std::vector<DirectiveRule> &rules,
           std::string_view inferred_direction_target) {
    using Rank = std::tuple<bool, size_t, bool>;
    struct Candidate {
        Rank rank;
        EffectiveDirective directive;
        std::string conflict;
    };
    std::map<DirectiveSite, Candidate> candidates;
    auto add = [&](const Directive &d, Rank rank, RepresentationSource by,
               const std::string &source) {
        std::string target = d.target;
        if (d.key == DirectiveKey::Dir && target.empty()) {
            target = inferred_direction_target;
        } else if (d.key != DirectiveKey::Dir && target == "return") {
            target.clear();
        }

        const DirectiveSite site{d.key, target};
        auto items = d.items;
        std::ranges::sort(items);
        items.erase(std::unique(items.begin(), items.end()), items.end());
        EffectiveDirective effective{d.value, by, source, std::move(items)};
        auto [it, inserted] = candidates.try_emplace(site, Candidate{rank, effective, ""});
        auto &current = it->second;
        if (!inserted && rank > current.rank) {
            current = {rank, std::move(effective), ""};
        } else if (!inserted && rank == current.rank &&
               (d.value != current.directive.value ||
                effective.items != current.directive.items)) {
            current.conflict =
                "conflicting xport " + std::string(directive_name(d.key)) +
                (d.target.empty() ? "" : "." + d.target) + " directives (" +
                current.directive.source + " and " + source + ")";
        }
    };
    for (const auto &d : inlines) {
        add(d, {true, name.size(), false}, RepresentationSource::Inline, "inline");
    }

    for (const auto &rule : rules) {
        if (!matches(rule.select, name)) {
            continue;
        }

        const auto literal = static_cast<size_t>(std::ranges::count_if(
            rule.select, [](char c) { return c != '*' && c != '?'; }));
        for (const auto &d : rule.directives) {
            add(d, {literal == rule.select.size(), literal, true},
                RepresentationSource::Config, rule.source);
        }
    }

    Directives out;
    for (auto &[site, candidate] : candidates) {
        if (!candidate.conflict.empty()) {
            return std::unexpected(candidate.conflict);
        }

        out.emplace(site, std::move(candidate.directive));
    }

    return out;
}

namespace {

void record_fact(RepresentationSource &by, std::string &why, const DirectiveSite &site,
         const EffectiveDirective &d) {
    by = std::max(by, d.by);
    if (!why.empty()) {
        why += "; ";
    }

    why += std::string(directive_name(site.first)) +
           (site.second.empty() ? "" : "." + site.second) + "=";
    if (site.first == DirectiveKey::OneOf) {
        std::ostringstream values;
        for (size_t i = 0; i < d.items.size(); ++i) {
            values << (i == 0 ? "" : ", ") << std::quoted(d.items[i]);
        }

        why += "[" + values.str() + "]";
    } else {
        why += d.value;
    }

    if (d.by == RepresentationSource::Config) {
        // Rule numbers and spelling are retained, independent of where the config
        // was loaded.
        const auto rule = d.source.rfind("[[rule]]");
        if (rule != std::string::npos) {
            why += " from " + d.source.substr(rule);
        }
    }
}

bool pointer_form(Form f) { return f == Form::Pointer || f == Form::ConstPointer; }

using Number = std::variant<int64_t, uint64_t, double>;

std::optional<Number> number(Dtype type, const std::string &text) {
    switch (type) {
    case Dtype::F32:
    case Dtype::F64:
        if (auto v = real(text)) {
            return Number(*v);
        }

        break;
    case Dtype::U8:
    case Dtype::U16:
    case Dtype::U32:
    case Dtype::U64:
        if (auto v = integer<uint64_t>(text)) {
            return Number(*v);
        }

        break;
    case Dtype::I8:
    case Dtype::I16:
    case Dtype::I32:
    case Dtype::I64:
        if (auto v = integer<int64_t>(text)) {
            return Number(*v);
        }

        break;
    case Dtype::Bool:
        if (text == "true" || text == "false") {
            return Number(static_cast<int64_t>(text == "true"));
        }

        break;
    }

    return std::nullopt;
}

std::string decimal(const Number &value) {
    if (const auto *f = std::get_if<double>(&value)) {
        std::ostringstream text;
        text << std::setprecision(17) << *f;
        return text.str();
    }

    if (const auto *u = std::get_if<uint64_t>(&value)) {
        return std::to_string(*u);
    }

    return std::to_string(std::get<int64_t>(value));
}

std::expected<void, std::string> add_constraint(Extraction &model, TypeUse &use,
                        const DirectiveSite &site,
                        const EffectiveDirective &directive) {
    const Type &type = model.types[static_cast<size_t>(use.type)];
    const bool numeric = type.kind == Kind::Scalar && type.dtype != Dtype::Bool;
    const bool sized =
        type.kind == Kind::String || type.kind == Kind::Array || type.kind == Kind::Accessor;
    Constraint c{ConstraintKind::Min, {}, directive.by, ""};
    switch (site.first) {
    case DirectiveKey::Min:
    case DirectiveKey::Max:
        c.kind =
            site.first == DirectiveKey::Min ? ConstraintKind::Min : ConstraintKind::Max;
        if (!numeric) {
            return std::unexpected("numeric bounds require a numeric scalar");
        }

        if (auto bound = number(type.dtype, directive.value)) {
            c.values = {decimal(*bound)};
        } else {
            return std::unexpected(
                "bound is outside the numeric kind or is not an exact integer");
        }

        if (c.kind == ConstraintKind::Max) {
            auto min = std::ranges::find(use.constraints, ConstraintKind::Min,
                             &Constraint::kind);
            if (min != use.constraints.end() &&
                *number(type.dtype, min->values.front()) >
                *number(type.dtype, c.values.front())) {
                return std::unexpected("min exceeds max");
            }
        }

        break;
    case DirectiveKey::OneOf:
        c.kind = ConstraintKind::OneOf;
        for (const auto &item : directive.items) {
            if (type.kind == Kind::Scalar) {
                auto value = number(type.dtype, item);
                if (!value) {
                    return std::unexpected("allowed value '" + item +
                                   "' has the wrong numeric kind");
                }

                // A float parameter is rounded to native precision before the
                // check.
                if (type.dtype == Dtype::F32) {
                    const float f =
                        static_cast<float>(std::get<double>(*value));
                    if (!std::isfinite(f)) {
                        return std::unexpected("allowed value '" + item +
                                       "' overflows f32");
                    }

                    *value = static_cast<double>(f);
                }

                c.values.push_back(decimal(*value));
            } else if (type.kind == Kind::Enum) {
                const auto &members =
                    model.enums[static_cast<size_t>(type.decl)].enumerators;
                auto member = std::ranges::find(
                    members, item, &std::pair<std::string, int64_t>::first);
                if (member == members.end()) {
                    return std::unexpected("unknown enum member '" + item +
                                   "'");
                }

                c.values.push_back(std::to_string(member->second));
            } else if (type.kind == Kind::String) {
                c.values.push_back(item);
            } else {
                return std::unexpected("one_of requires a scalar, enum or string");
            }
        }

        break;
    case DirectiveKey::NonEmpty:
    case DirectiveKey::Length:
        if (!sized) {
            return std::unexpected("length constraints require a string or collection");
        }

        c.kind = site.first == DirectiveKey::Length ? ConstraintKind::Length
                                : ConstraintKind::NonEmpty;
        if (c.kind == ConstraintKind::Length) {
            c.values = length_bounds(directive.value);
            auto nonempty = std::ranges::find(use.constraints, ConstraintKind::NonEmpty,
                              &Constraint::kind);
            if (c.values.back() == "0" && nonempty != use.constraints.end()) {
                return std::unexpected("length conflicts with non_empty");
            }
        } else if (directive.value == "false") {
            return {};
        }

        break;
    case DirectiveKey::Finite:
        if (type.kind != Kind::Scalar ||
            (type.dtype != Dtype::F32 && type.dtype != Dtype::F64)) {
            return std::unexpected("finite requires a floating-point scalar");
        }

        if (directive.value == "false") {
            return {};
        }

        c.kind = ConstraintKind::Finite;
        break;
    default:
        std::unreachable();
    }

    record_fact(c.by, c.reason, site, directive);
    use.constraints.push_back(std::move(c));
    return {};
}

} // namespace

std::expected<void, std::string> apply_directives(Extraction &model, Function &f,
                          const Directives &directives,
                          InferContracts &contracts,
                          ExceptionResolver &exception) {
    std::vector<Warning> warnings;
    // What a directive states about the result and the parameters is resolved together with the
    // conventions, rules and configured facts of each contract.
    StatedFacts stated;
    for (const auto &[site, directive] : directives) {
        const auto &[key, target] = site;
        const std::string &value = directive.value;
        const bool parameter = std::ranges::contains(f.params, target, &Parameter::name);
        switch (key) {
        case DirectiveKey::Ownership:
            if (target.empty()) {
                contracts::put(stated.result, ownership_facts::ownership,
                           contracts::enum_of<Own>(value).value());
            } else if (parameter) {
                stated.consumes[target].ownership =
                    contracts::enum_of<Own>(value).value();
            }

            break;
        case DirectiveKey::Parent:
            if (target.empty()) {
                contracts::put(stated.result, ownership_facts::parent,
                           value == "self" || value == "static" ||
                               value == "unknown"
                           ? value
                           : "param:" + value);
            }

            break;
        case DirectiveKey::Nullable:
            if (parameter) {
                stated.consumes[target].nullable = value == "true";
            }

            break;
        case DirectiveKey::Mutability:
            if (parameter) {
                stated.consumes[target].writable = value == "writable";
            }

            break;
        case DirectiveKey::Dir:
            if (parameter) {
                contracts::put(stated.directions[target],
                           direction_facts::direction,
                           contracts::enum_of<Dir>(value).value());
            }

            break;
        default:
            break;
        }
    }

    if (auto inferred = infer_function(model, f, warnings, contracts, stated); !inferred) {
        return std::unexpected(inferred.error());
    }

    ExceptionSite failing;
    static_cast<SignaturePosition &>(failing) = function_position(f);
    failing.function = f.kind;
    failing.noexcept_declared = f.noexcept_declared;
    contracts::FactSet reporting;
    if (const auto at = directives.find({DirectiveKey::Error, ""}); at != directives.end()) {
        contracts::put(reporting, exception_facts::reporting,
                   at->second.value == "status" ? Reporting::Status
                                : Reporting::Exceptions);
    }

    auto status = exception.status_only(failing, reporting);
    if (!status) {
        return std::unexpected(status.error());
    }

    f.status_only = status->status_only;
    if (f.status_only) {
        f.throws.clear();
    }

    if (!status->stated_by.empty()) {
        f.directive_source = std::max(f.directive_source, RepresentationSource::Config);
        f.directive_reason += (f.directive_reason.empty() ? "" : "; ") +
                      std::string("reporting from ") + status->stated_by;
    }

    for (const auto &[site, directive] : directives) {
        const auto &[key, target] = site;
        const auto &value = directive.value;
        auto invalid = [&](std::string reason) {
            return std::unexpected(std::string(directive_name(key)) +
                           (target.empty() ? "" : "." + target) + "=" + value +
                           ": " + reason);
        };
        switch (key) {
        case DirectiveKey::Ignore:
            continue;
        case DirectiveKey::Rename:
            if (f.kind == FunctionKind::Ctor) {
                return invalid("constructors take their name from the class");
            }

            if (f.native_name.empty()) {
                f.native_name = f.name;
            }

            f.native_qualified_name = f.qualified_name();
            f.name = value;
            record_fact(f.directive_source, f.directive_reason, site, directive);
            continue;
        case DirectiveKey::Error:
            record_fact(f.directive_source, f.directive_reason, site, directive);
            continue;
        case DirectiveKey::Representation:
            return invalid("representation applies to records");
        default:
            break;
        }

        Parameter *param = nullptr;
        if ((!target.empty() && target != "return") || key == DirectiveKey::Dir) {
            if (target.empty() && f.params.size() == 1) {
                param = &f.params.front();
            } else {
                auto at = std::ranges::find(f.params, target, &Parameter::name);
                if (at != f.params.end()) {
                    param = &*at;
                }
            }

            if (param == nullptr) {
                return invalid("name a parameter of this declaration");
            }
        }

        TypeUse &use = param == nullptr ? f.ret : param->use;
        const Type &type = model.types[static_cast<size_t>(use.type)];
        const bool handle = type.kind == Kind::Class;
        switch (key) {
        case DirectiveKey::Ownership: {
            if (param == nullptr || handle) {
                break; // settled by the ownership and consume contracts
            }

            const Own own = contracts::enum_of<Own>(value).value();
            if (own != use.access.own &&
                !(handle && param == nullptr && value == "owned" &&
                  use.form == Form::Pointer)) {
                return invalid("ownership contradicts the native type");
            }

            if (own != use.access.own) {
                use.access = {Own::Owned, ParentKind::Unknown, 0,
                          use.access.writable, use.access.nullable};
            }

            break;
        }
        case DirectiveKey::Nullable: {
            if (handle && param != nullptr) {
                break; // a class argument: settled by the consume contract
            }

            const bool nullable = value == "true";
            if (type.kind == Kind::Optional || type.kind == Kind::Callback) {
                if (!nullable) {
                    Constraint c{ConstraintKind::NonNull, {}, directive.by, ""};
                    record_fact(c.by, c.reason, site, directive);
                    use.constraints.push_back(std::move(c));
                }

                use.access.nullable = nullable;
                if (nullable) {
                    break;
                }

                continue;
            }

            if (param != nullptr && param->dir == Dir::Out && nullable) {
                return invalid("an output-only parameter needs a non-null slot");
            }

            if (nullable != use.access.nullable &&
                !(handle && (pointer_form(use.form) || use.form == Form::UniquePtr ||
                     use.form == Form::SharedPtr))) {
                return invalid(
                    "nullability contradicts the native type or pointer contract");
            }

            use.access.nullable = nullable;
            break;
        }
        case DirectiveKey::Mutability: {
            if (handle && param != nullptr) {
                break; // a class argument: settled by the consume contract
            }

            const bool writable = value == "writable";
            if (writable != use.access.writable &&
                !(handle && param == nullptr && !writable)) {
                return invalid(
                    "mutability contradicts the native type or pointer contract");
            }

            if (!writable && use.access.own != Own::Borrowed && use.access.writable) {
                return invalid("a read-only handle must borrow its storage");
            }

            use.access.writable = writable;
            break;
        }
        case DirectiveKey::Dir:
            break; // settled by the direction contract
        case DirectiveKey::Parent:
            if (param != nullptr) {
                return invalid("parent applies to a result, not a parameter");
            }

            break; // settled with the ownership by the ownership contract
        case DirectiveKey::Min:
        case DirectiveKey::Max:
        case DirectiveKey::OneOf:
        case DirectiveKey::NonEmpty:
        case DirectiveKey::Length:
        case DirectiveKey::Finite:
            if (auto constraint = add_constraint(model, use, site, directive);
                !constraint) {
                return invalid(constraint.error());
            }

            continue;
        case DirectiveKey::Layout:
            if (type.kind != Kind::Array && type.kind != Kind::Accessor) {
                return invalid("layout applies to a collection use");
            }

            if (value == "view" &&
                (param != nullptr || type.kind != Kind::Array ||
                 model.types[static_cast<size_t>(type.args[0])].kind != Kind::Scalar ||
                 model.types[static_cast<size_t>(type.args[0])].dtype != Dtype::F64 ||
                 std::ranges::any_of(
                 f.params, [](const Parameter &p) { return p.dir != Dir::In; }))) {
                return invalid("a view requires a single double-array result");
            }

            use.layout = value == "copy" ? Layout::Copy : Layout::View;
            break;
        default:
            break;
        }

        if (use.decided_by == RepresentationSource::Inferred) {
            use.why.clear();
        }

        record_fact(use.decided_by, use.why, site, directive);
    }

    for (const Parameter &p : f.params) {
        const Type &type = model.types[static_cast<size_t>(p.use.type)];
        if (!directives.empty() && type.kind == Kind::Pointer &&
            type.indirection.extent == ExtentKind::FromParam &&
            f.params[static_cast<size_t>(type.indirection.param)].dir != Dir::In) {
            return std::unexpected("the extent of '" + p.name +
                           "' needs an integer input parameter");
        }
    }

    model.warnings.insert(model.warnings.end(), warnings.begin(), warnings.end());
    return {};
}

} // namespace xport
