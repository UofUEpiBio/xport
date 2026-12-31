#ifndef XPORT_AST_EVIDENCE_HPP
#define XPORT_AST_EVIDENCE_HPP

#include <clang/AST/ASTContext.h>
#include <clang/AST/Decl.h>

#include "contracts/pointer.hpp"

namespace xport::ast {

bool written_before_read(const clang::FunctionDecl *fd, unsigned index, bool pointer);
Evidence evidence_of(clang::ASTContext &context, const clang::FunctionDecl *fd, unsigned index);

} // namespace xport::ast

#endif
