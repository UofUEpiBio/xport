#include <memory>
#include <string>
#include <vector>

inline std::unique_ptr<std::vector<double>> make_values() {
    return std::make_unique<std::vector<double>>(3);
}
