#ifndef XPORT_SYMBOL_HPP
#define XPORT_SYMBOL_HPP

#include <string>

#include "api/model.hpp"

namespace xport {

const char *dtype_name(Dtype d); // "i32", "f64", ...

std::string canonical_signature(const Extraction &model, const Function &f);

std::string shim_symbol(const std::string &library, const Extraction &model, const Function &f,
            bool disambiguate = false);

std::string type_symbol(const std::string &library, const ClassDecl &c);

std::string struct_c_name(const std::string &library, const StructDecl &s);

} // namespace xport

#endif
