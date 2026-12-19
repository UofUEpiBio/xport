#ifndef XPORT_SHIM_EMIT_HPP
#define XPORT_SHIM_EMIT_HPP

#include <string>
#include <vector>

#include "emission/plan.hpp"
#include "emission/tar.hpp"

namespace xport {

std::string c_type(Dtype d); // the C99 type a scalar has in the ABI

std::string layer2_header(const Plan &plan);
std::string layer1_source(const Plan &plan);

std::vector<TarEntry> export_files(const Plan &plan);

} // namespace xport

#endif
