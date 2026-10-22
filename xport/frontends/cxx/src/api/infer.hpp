#ifndef XPORT_INFER_HPP
#define XPORT_INFER_HPP

#include <expected>
#include <unordered_map>

#include "api/model.hpp"
#include "consume/contract.hpp"
#include "direction/contract.hpp"
#include "ownership/contract.hpp"

namespace xport {

struct InferContracts {
    OwnershipResolver &ownership;
    DirectionResolver &direction;
    ConsumeResolver &consume;
};

struct StatedFacts {
    contracts::FactSet result;					// ownership, parent
    std::unordered_map<std::string, contracts::FactSet> directions; // by parameter: direction
    std::unordered_map<std::string, ConsumeDirectives> consumes;	// by parameter
};

void infer(Extraction &extraction);

std::expected<void, std::string> infer_function(const Extraction &extraction, Function &function,
                        std::vector<Warning> &warnings,
                        InferContracts &contracts,
                        const StatedFacts &stated = {});

struct Receiver {
    Access access;
    std::string why;
};

Receiver receiver_of(const Function &f);

} // namespace xport

#endif
