#ifndef XPORT_AST_ANNOTATIONS_HPP
#define XPORT_AST_ANNOTATIONS_HPP

#include <clang/AST/ASTContext.h>
#include <clang/AST/Decl.h>
#include <llvm/ADT/StringRef.h>

#include <expected>
#include <optional>
#include <string>
#include <unordered_map>
#include <vector>

#include "contracts/callback.hpp"
#include "contracts/pointer.hpp"

namespace xport::ast {

std::optional<llvm::StringRef> comment_directive(llvm::StringRef line);
std::vector<std::string> annotation_texts(const clang::Decl *decl, const clang::ASTContext &context);
bool contract_annotation(llvm::StringRef key);
std::expected<std::unordered_map<std::string, PointerFacts>, std::string>
pointer_annotations(const clang::Decl *decl, bool on_function, const clang::ASTContext &context);
std::expected<std::unordered_map<std::string, contracts::FactSet>, std::string>
callback_annotations(const clang::Decl *decl, bool on_function, const clang::ASTContext &context);

} // namespace xport::ast

#endif
