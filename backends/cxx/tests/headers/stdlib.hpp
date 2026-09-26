// Standard-library header parse: the Phase 0 spike (plan section 7, Wiring).
#include <memory>
#include <string>
#include <vector>

inline std::unique_ptr<std::vector<double>>
make_values()
{
	return std::make_unique<std::vector<double>>(3);
}
