#ifndef XPORT_API_SIGNATURE_HPP
#define XPORT_API_SIGNATURE_HPP

#include <set>
#include <string>
#include <vector>

#include "api/model.hpp"

namespace xport {

inline constexpr const char *return_position = "return";
inline constexpr const char *function_target = "function";

struct SignaturePosition {
    std::string declaration;
    std::string instance;
    std::string parameter;
    std::string where;
    std::vector<std::string> scope;
};

inline std::string instance_of(const Function &f) {
    return f.where.file + ":" + std::to_string(f.where.line);
}

inline SignaturePosition function_position(const Function &f) {
    return {f.qualified_name(), instance_of(f), function_target,
        "function " + f.qualified_name(), f.scope};
}

inline SignaturePosition parameter_position(const Function &f, const Parameter &p) {
    return {f.qualified_name(), instance_of(f), p.name, "parameter '" + p.name + "'", f.scope};
}

inline SignaturePosition result_position(const Function &f) {
    return {f.qualified_name(), instance_of(f), return_position, "result", f.scope};
}

class PositionLedger {
public:
    void record(const std::string &declaration, const std::string &instance,
            const std::string &parameter, const std::string &path) {
        seen_.insert(key(declaration, instance, parameter, path));
    }

    bool contains(const std::string &declaration, const std::string &instance,
              const std::string &parameter, const std::string &path) const {
        return seen_.contains(key(declaration, instance, parameter, path));
    }

private:
    static std::string key(const std::string &declaration, const std::string &instance,
                   const std::string &parameter, const std::string &path) {
        return declaration + '\x1f' + instance + '\x1f' + parameter + '\x1f' + path;
    }

    std::set<std::string> seen_;
};

} // namespace xport

#endif
