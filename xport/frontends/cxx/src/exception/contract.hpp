#ifndef XPORT_EXCEPTION_CONTRACT_HPP
#define XPORT_EXCEPTION_CONTRACT_HPP

#include <expected>
#include <string>
#include <vector>

#include "api/model.hpp"
#include "api/signature.hpp"
#include "contracts/engine.hpp"
#include "contracts/typed.hpp"

namespace xport {

enum class Reporting { Exceptions, Status };

namespace contracts {
template <> struct Vocabulary<Reporting> {
    static constexpr Reporting last = Reporting::Status;
    static constexpr Named<Reporting> names[] = {{Reporting::Exceptions, "exceptions"},
                             {Reporting::Status, "status"}};
};
} // namespace contracts

namespace exception_facts {
inline constexpr contracts::Key<Reporting> reporting{"reporting"};
}

struct ExceptionSite : SignaturePosition {
    ExceptionSite() {
        where = "function";
        parameter = function_target;
    }

    FunctionKind function = FunctionKind::Free;
    bool noexcept_declared = false; // evidence: the function says it cannot throw
};

const contracts::Schema &exception_schema();
std::expected<contracts::FactSet, std::string> parse_exception_facts(std::string_view text);

class ExceptionResolver {
public:
    static std::expected<ExceptionResolver, std::string>
    make(const std::vector<std::string> &facts, const std::vector<std::string> &rules,
         RuleProfile profile = RuleProfile::Modern);
    ExceptionResolver(ExceptionResolver &&) noexcept;
    ExceptionResolver &operator=(ExceptionResolver &&) noexcept;
    ~ExceptionResolver();

    struct Decision {
        bool status_only = false;
        std::string stated_by; // "config fact" or "rule NAME" when a source chose it
    };
    std::expected<Decision, std::string> status_only(const ExceptionSite &site,
                             const contracts::FactSet &stated);
    std::vector<std::string> unused() const;

private:
    explicit ExceptionResolver(contracts::Client client);
    contracts::Client client_;
};

} // namespace xport

#endif
