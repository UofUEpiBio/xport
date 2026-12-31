#ifndef XPORT_AST_DECLARATIONS_HPP
#define XPORT_AST_DECLARATIONS_HPP

#include <clang/AST/ASTContext.h>
#include <clang/AST/DeclCXX.h>

#include <expected>
#include <string>
#include <vector>

#include "api/model.hpp"

namespace xport::ast {

std::expected<std::vector<std::string>, std::string> name_parts(const clang::NamedDecl *decl);
std::string join(const std::vector<std::string> &parts, const std::string &separator);
std::string std_name(const clang::NamedDecl *decl);
bool has_public_access(const clang::NamedDecl *decl);

struct Lowered {
	Dtype dtype;
	std::string cxx;
};

std::expected<Lowered, std::string> lower_scalar(clang::QualType type, const clang::ASTContext &context);

} // namespace xport::ast

#endif
