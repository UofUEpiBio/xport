#ifndef XPORT_CONSUME_CONTRACT_HPP
#define XPORT_CONSUME_CONTRACT_HPP

#include <expected>
#include <optional>
#include <string>
#include <vector>

#include "api/model.hpp"
#include "api/signature.hpp"
#include "api/vocabulary.hpp"
#include "contracts/engine.hpp"
#include "contracts/typed.hpp"

namespace xport {

struct ConsumeSite : SignaturePosition {
    FunctionKind function = FunctionKind::Free;
    Form form = Form::Value;
    bool copyable = false; // the class can be copied
};

enum class Transfer {
    Copy,	 // a copy of the object, which stays in the handle
    Move,	 // the object moves out of the handle
    Borrow,	 // the object stays where it is, for the call
    Share,	 // the callee shares ownership
    Observe, // the callee observes it without owning it
};

namespace contracts {
template <> struct Vocabulary<Transfer> {
    static constexpr Transfer last = Transfer::Observe;
    static constexpr Named<Transfer> names[] = {
        {Transfer::Copy, "copy"},	    {Transfer::Move, "move"},
        {Transfer::Borrow, "borrow"},   {Transfer::Share, "share"},
        {Transfer::Observe, "observe"},
    };
};
} // namespace contracts

struct ConsumeDirectives {
    std::optional<Own> ownership;
    std::optional<bool> nullable;
    std::optional<bool> writable;
};

struct ConsumedArgument {
    Own own = Own::Borrowed;
    bool writable = false;
    bool nullable = false;
    std::string nullable_by; // "config fact" or "rule NAME" when a source chose it
};

const contracts::Schema &consume_schema();
contracts::Site consume_engine_site(const ConsumeSite &site);
std::expected<contracts::FactSet, std::string> parse_consume_facts(std::string_view text);

class ConsumeResolver {
public:
    static std::expected<ConsumeResolver, std::string>
    make(const std::vector<std::string> &facts, const std::vector<std::string> &rules,
         RuleProfile profile = RuleProfile::Modern);
    ConsumeResolver(ConsumeResolver &&) noexcept;
    ConsumeResolver &operator=(ConsumeResolver &&) noexcept;
    ~ConsumeResolver();

    std::expected<ConsumedArgument, std::string> resolve(const ConsumeSite &site,
                                 const ConsumeDirectives &directives);
    std::vector<std::string> unused() const;

private:
    explicit ConsumeResolver(contracts::Client client);
    contracts::Client client_;
};

} // namespace xport

#endif
