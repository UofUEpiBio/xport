#ifndef XPORT_GAD_EMIT_HPP
#define XPORT_GAD_EMIT_HPP

#include <expected>
#include <string>

#include "emission/plan.hpp"

namespace xport {

std::expected<std::string, std::string> build_gad_cbor(const Plan &plan);

} // namespace xport

#endif
