#ifndef XPORT_TAR_HPP
#define XPORT_TAR_HPP

#include <expected>
#include <string>
#include <vector>

namespace xport {

struct TarEntry {
    std::string path;
    std::string contents;
};

std::expected<std::string, std::string> write_tar(std::vector<TarEntry> entries);

} // namespace xport

#endif
