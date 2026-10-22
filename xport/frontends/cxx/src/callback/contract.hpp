#ifndef XPORT_CALLBACK_CONTRACT_HPP
#define XPORT_CALLBACK_CONTRACT_HPP

#include <expected>
#include <memory>
#include <optional>
#include <set>
#include <string>
#include <vector>

#include "api/model.hpp"
#include "api/signature.hpp"
#include "contracts/engine.hpp"

namespace xport {

struct CallbackSite : SignaturePosition {
    std::string path; // reserved: a callable is a direct parameter or result today
};

const contracts::Schema &callback_schema();
std::expected<contracts::FactSet, std::string> parse_callback_facts(std::string_view text);

class CallbackContractResolver {
public:
    static std::expected<CallbackContractResolver, std::string>
    make(const std::vector<std::string> &contracts);
    CallbackContractResolver(CallbackContractResolver &&) noexcept;
    CallbackContractResolver &operator=(CallbackContractResolver &&) noexcept;
    ~CallbackContractResolver();

    std::expected<std::optional<InvocationContract>, std::string>
    resolve(const CallbackSite &site, const contracts::FactSet &inline_facts);

    std::expected<void, std::string> audit(const Extraction &extraction) const;

    std::vector<std::string> unused() const;

private:
    struct Impl;
    explicit CallbackContractResolver(std::unique_ptr<Impl> impl);
    std::unique_ptr<Impl> impl_;
};

} // namespace xport

#endif
