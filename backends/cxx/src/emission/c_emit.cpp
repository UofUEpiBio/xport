// first attempt: emit plain C declarations for each function.
// abandoned for the shim approach, kept around until shim_emit covers classes.
#include "emission/plan.hpp"

#include <ostream>
#include <string>

namespace xport {

static std::string c_type_name(const std::string &cxx_name) {
    std::string out = cxx_name;
    for (auto &c : out)
        if (c == ':' || c == '<' || c == '>' || c == ' ' || c == ',')
            c = '_';
    return out;
}

void emit_c_declarations(std::ostream &out, const EmissionPlan &plan) {
    for (const auto &fn : plan.functions) {
        out << "int " << c_type_name(fn.qualified_name) << "(";
        for (size_t i = 0; i < fn.parameters.size(); ++i) {
            if (i) out << ", ";
            out << "void *arg" << i;
        }
        out << ");\n";
    }
}

} // namespace xport
