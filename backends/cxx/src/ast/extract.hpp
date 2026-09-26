#ifndef XPORT_AST_EXTRACT_HPP
#define XPORT_AST_EXTRACT_HPP

#include <expected>
#include <string>

#include "api/model.hpp"
#include "config/options.hpp"

namespace xport::ast {

std::expected<Extraction, std::string> extract(const Options &options);

} // namespace xport::ast

#endif
