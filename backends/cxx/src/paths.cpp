#include "paths.hpp"

#include <filesystem>

namespace fs = std::filesystem;

namespace xport {

std::optional<std::string> relative_to_roots(const std::string &file,
                         const std::vector<std::string> &roots) {
    std::error_code ec;
    const fs::path real = fs::weakly_canonical(file, ec);
    for (const std::string &root : roots) {
        const fs::path r = fs::weakly_canonical(root, ec);
        const fs::path rel = real.lexically_relative(r);
        if (!rel.empty() && *rel.begin() != "..") {
            return rel.generic_string();
        }
    }

    return std::nullopt;
}

} // namespace xport
