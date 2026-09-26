#ifndef XPORT_PATHS_HPP
#define XPORT_PATHS_HPP

#include <optional>
#include <string>
#include <vector>

namespace xport {

std::optional<std::string> relative_to_roots(const std::string &file,
                         const std::vector<std::string> &roots);

} // namespace xport

#endif
