#ifndef XPORT_DIRECTIVES_HPP
#define XPORT_DIRECTIVES_HPP

#include <expected>
#include <map>
#include <string>
#include <string_view>
#include <vector>

#include "api/infer.hpp"
#include "api/model.hpp"
#include "exception/contract.hpp"
#include "ownership/contract.hpp"

namespace xport {

enum class DirectiveKey {
    Ignore,
    Rename,
    Ownership,
    Dir,
    Nullable,
    Mutability,
    Parent,
    Layout,
    Error,
    Representation,
    Min,
    Max,
    OneOf,
    NonEmpty,
    Length,
    Finite
};

struct Directive {
    DirectiveKey key;
    std::string target;
    std::string value;
    std::vector<std::string> items = {};
};

struct DirectiveRule {
    std::string select;
    std::vector<Directive> directives;
    std::string source;
};

struct EffectiveDirective {
    std::string value;
    RepresentationSource by;
    std::string source;
    std::vector<std::string> items;
};

using DirectiveSite = std::pair<DirectiveKey, std::string>;
using Directives = std::map<DirectiveSite, EffectiveDirective>;

std::string_view directive_name(DirectiveKey key);
std::expected<Directive, std::string> parse_directive(std::string_view text);
std::expected<void, std::string> validate_directive(const Directive &d);
std::expected<Directives, std::string>
resolve_directives(std::string_view name, const std::vector<Directive> &inlines,
           const std::vector<DirectiveRule> &rules,
           std::string_view inferred_direction_target = {});

std::expected<void, std::string> apply_directives(Extraction &model, Function &function,
                          const Directives &directives,
                          InferContracts &contracts,
                          ExceptionResolver &exception);

} // namespace xport

#endif
