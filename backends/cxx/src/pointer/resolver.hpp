#ifndef XPORT_POINTER_CONTRACT_RESOLVER_HPP
#define XPORT_POINTER_CONTRACT_RESOLVER_HPP

#include <expected>
#include <memory>
#include <string>
#include <vector>

#include "api/model.hpp"
#include "pointer/contract.hpp"

namespace xport {

struct PointerContractSettings {
    std::vector<std::string> contracts; // DECLARATION#PARAMETER[#PATH]=FACTS
    std::vector<std::string> rules;	    // NAME: WHEN => FACTS
    RuleProfile profile = RuleProfile::Modern;
};

class PointerContractResolver {
public:
    static std::expected<PointerContractResolver, std::string>
    make(const PointerContractSettings &settings);
    PointerContractResolver(PointerContractResolver &&) noexcept;
    PointerContractResolver &operator=(PointerContractResolver &&) noexcept;
    ~PointerContractResolver();

    std::expected<Indirection, std::string>
    resolve_pointer(const PointerSite &site, const PointerFacts &inline_facts,
            const PointerFacts &directives = {},
            RepresentationSource source = RepresentationSource::Inferred);

    struct HandleAnswer {
        Lifetime lifetime = Lifetime::Call;
        std::string reason;
    };
    std::expected<HandleAnswer, std::string> resolve_handle(const PointerSite &site,
                                const PointerFacts &inline_facts);

    std::expected<size_t, std::string> callback_result_parent(const PointerSite &site,
                                  const PointerFacts &inline_facts);

    void note_fixed(const std::string &declaration, const std::string &instance,
            const std::string &parameter, const std::string &path);

    std::expected<void, std::string> audit(const Extraction &extraction) const;

    std::vector<std::string> unused() const;
    RuleProfile profile() const;

private:
    struct Impl;
    explicit PointerContractResolver(std::unique_ptr<Impl> impl);
    std::unique_ptr<Impl> impl_;
};

} // namespace xport

#endif
