#ifndef XPORT_DIRECTION_CONTRACT_HPP
#define XPORT_DIRECTION_CONTRACT_HPP

#include <expected>
#include <string>
#include <vector>

#include "api/model.hpp"
#include "api/signature.hpp"
#include "api/vocabulary.hpp"
#include "contracts/engine.hpp"
#include "contracts/typed.hpp"

namespace xport {

enum class DirectionKind {
    Value,	    // a value passed by reference or pointer
    Pointer,    // a raw pointer the pointer contracts resolved
    Collection, // a collection with writable pointees: copied in, updated values come back
    Span,	    // a span: borrowed for the call, its updated elements come back
    Callable,   // a callable: always an input
};

namespace contracts {
template <> struct Vocabulary<DirectionKind> {
    static constexpr DirectionKind last = DirectionKind::Callable;
    static constexpr Named<DirectionKind> names[] = {
        {DirectionKind::Value, "value"},	       {DirectionKind::Pointer, "pointer"},
        {DirectionKind::Collection, "collection"}, {DirectionKind::Span, "span"},
        {DirectionKind::Callable, "callable"},
    };
};
} // namespace contracts

namespace direction_facts {
inline constexpr contracts::Key<Dir> direction{"direction"};
}

struct DirectionSite : SignaturePosition {
    FunctionKind function = FunctionKind::Free;
    DirectionKind kind = DirectionKind::Value;
    Form form = Form::Value;
    bool writable = false;	  // the callee can change what the parameter refers to
    bool buffer = false;	  // more than one element
    bool output_slot = false; // one slot the call can fill without reading it
    bool const_elements = false;
    bool written_first = false; // evidence: the body assigns it before anything reads it
};

const contracts::Schema &direction_schema();
contracts::Site direction_engine_site(const DirectionSite &site);
std::expected<contracts::FactSet, std::string> parse_direction_facts(std::string_view text);

class DirectionResolver {
public:
    static std::expected<DirectionResolver, std::string>
    make(const std::vector<std::string> &facts, const std::vector<std::string> &rules,
         RuleProfile profile = RuleProfile::Modern);
    DirectionResolver(DirectionResolver &&) noexcept;
    DirectionResolver &operator=(DirectionResolver &&) noexcept;
    ~DirectionResolver();

    struct Decision {
        Dir direction = Dir::In;
        std::string stated_by; // "config fact" or "rule NAME" when a source chose it
    };
    std::expected<Decision, std::string> resolve(const DirectionSite &site,
                             const contracts::FactSet &stated);
    std::vector<std::string> unused() const;

private:
    explicit DirectionResolver(contracts::Client client);
    contracts::Client client_;
};

} // namespace xport

#endif
