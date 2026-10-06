#ifndef XPORT_OWNERSHIP_CONTRACT_HPP
#define XPORT_OWNERSHIP_CONTRACT_HPP

#include <expected>
#include <memory>
#include <string>
#include <vector>

#include "api/model.hpp"
#include "api/signature.hpp"
#include "api/vocabulary.hpp"
#include "contracts/engine.hpp"
#include "contracts/typed.hpp"

namespace xport {

struct ParentCandidate {
    std::string name;
    bool borrowed_handle = false; // a class passed by pointer or lvalue reference
    int index = 0;		      // position in the GAD's parameters (the receiver is first)
};

struct OwnershipSite : SignaturePosition {
    OwnershipSite() {
        where = "result";
        parameter = return_position;
    }

    FunctionKind function = FunctionKind::Free;
    bool has_receiver = false;
    Form form = Form::Value;
    bool handle = false; // the result is a class handle
    bool borrowed_vector = false;
    Own native = Own::Owned; // what the native type establishes
    std::vector<ParentCandidate> candidates;
};

namespace ownership_facts {
inline constexpr contracts::Key<Own> ownership{"ownership"};
inline constexpr contracts::Key<std::string> parent{"parent"};
} // namespace ownership_facts

struct ResultOwnership {
    Own own = Own::Owned;
    ParentKind parent = ParentKind::Unknown;
    int parent_param = 0;
    bool parent_stated = false; // some source or rule said, even if it said unknown
    std::string parent_by;	    // "config fact" or "rule NAME" when a source chose it
};

const contracts::Schema &ownership_schema();
contracts::Site ownership_engine_site(const OwnershipSite &site);
std::expected<contracts::FactSet, std::string> parse_ownership_facts(std::string_view text);

struct OwnershipSettings {
    std::vector<std::string> facts; // DECLARATION#return=FACTS
    std::vector<std::string> rules; // NAME: WHEN => FACTS
    RuleProfile profile = RuleProfile::Modern;
};

class OwnershipResolver {
public:
    static std::expected<OwnershipResolver, std::string>
    make(const OwnershipSettings &settings);
    OwnershipResolver(OwnershipResolver &&) noexcept;
    OwnershipResolver &operator=(OwnershipResolver &&) noexcept;
    ~OwnershipResolver();

    std::expected<ResultOwnership, std::string> resolve(const OwnershipSite &site,
                                const contracts::FactSet &directives);

    std::vector<std::string> unused() const;

private:
    explicit OwnershipResolver(contracts::Client client);
    contracts::Client client_;
};

} // namespace xport

#endif
