#include "annotations.hpp"

#include <clang/AST/Attr.h>
#include <clang/AST/Comment.h>
#include <clang/AST/RawCommentList.h>
#include <clang/Basic/SourceManager.h>
#include <clang/Lex/Lexer.h>

namespace xport::ast {

using namespace clang;

namespace {

// The comment attached to this declaration itself, not to a redeclaration.
const RawComment *own_comment(const Decl *decl, const ASTContext &context) {
	const auto *parsed = context.getLocalCommentForDeclUncached(decl);
	if (parsed == nullptr) {
		return nullptr;
	}

	const auto [file, offset] = context.getSourceManager().getDecomposedExpansionLoc(parsed->getBeginLoc());
	const auto *comments = context.Comments.getCommentsInFile(file);
	if (comments == nullptr) {
		return nullptr;
	}

	auto after = comments->upper_bound(offset);
	return after == comments->begin() ? nullptr : std::prev(after)->second;
}

struct ContractAnnotation {
	std::string key, annotation, facts;
};

std::expected<std::vector<ContractAnnotation>, std::string>
contract_annotations(const Decl *decl, bool on_function, const ASTContext &context, llvm::StringRef kind) {
	std::vector<ContractAnnotation> out;
	for (const auto *redecl : decl->redecls()) {
		for (const std::string &annotation : annotation_texts(redecl, context)) {
			llvm::StringRef text = annotation;
			if (!text.consume_front("xport:")) {
				continue;
			}

			const auto [key, value] = text.split('=');
			llvm::StringRef path = key.trim();
			if (!path.consume_front(kind)) {
				continue;
			}

			if (!path.empty() && !path.consume_front(".")) {
				continue;
			}

			std::string parameter;
			if (on_function) {
				const auto [first, rest] = path.split('.');
				if (first.empty()) {
					return std::unexpected("xport:" + kind.str() +
							       " on a function needs PARAMETER[.PATH]");
				}

				parameter = first.str();
				path = rest;
			}

			out.push_back({parameter + "#" + path.str(), annotation, value.str()});
		}
	}

	return out;
}

} // namespace

std::optional<llvm::StringRef> comment_directive(llvm::StringRef line) {
	line = line.trim();
	if (line.consume_front("//")) {
		line = line.ltrim("/!< \t");
		if (line.starts_with("xport:")) {
			return line;
		}
	}

	return std::nullopt;
}

std::vector<std::string> annotation_texts(const Decl *decl, const ASTContext &context) {
	std::vector<std::string> texts;
	for (const auto *attr : decl->specific_attrs<AnnotateAttr>()) {
		texts.push_back(attr->getAnnotation().str());
	}

	const auto &sm = context.getSourceManager();
	if (const RawComment *comment = own_comment(decl, context)) {
		auto remaining = comment->getRawText(sm);
		while (!remaining.empty()) {
			auto [line, rest] = remaining.split('\n');
			if (auto directive = comment_directive(line)) {
				texts.push_back(directive->str());
			}

			remaining = rest;
		}
	}

	// Clang only associates certain documentation comment markers after
	// declarations. An ordinary xport comment can also follow the declaration on
	// the same line!
	const auto end =
	    Lexer::getLocForEndOfToken(sm.getExpansionLoc(decl->getEndLoc()), 0, sm, context.getLangOpts());
	if (end.isValid()) {
		const auto [file, offset] = sm.getDecomposedLoc(end);
		auto suffix = sm.getBufferData(file).substr(offset).split('\n').first.ltrim(" \t");
		if (suffix.consume_front(";") || suffix.consume_front(",")) {
			suffix = suffix.ltrim(" \t");
		}

		if (auto directive = comment_directive(suffix)) {
			texts.push_back(directive->str());
		}
	}

	return texts;
}

bool contract_annotation(llvm::StringRef key) {
	for (const llvm::StringRef kind : {"pointer", "callback"}) {
		if (key == kind || key.starts_with((kind + ".").str())) {
			return true;
		}
	}

	return false;
}

std::expected<std::unordered_map<std::string, PointerFacts>, std::string>
pointer_annotations(const Decl *decl, bool on_function, const ASTContext &context) {
	auto stated = contract_annotations(decl, on_function, context, "pointer");
	if (!stated) {
		return std::unexpected(stated.error());
	}

	std::unordered_map<std::string, PointerFacts> out;
	for (const ContractAnnotation &item : *stated) {
		auto facts = parse_pointer_facts(item.facts);
		if (!facts) {
			return std::unexpected("annotation '" + item.annotation + "': " + facts.error());
		}

		out[item.key].overlay(*facts);
	}

	return out;
}

std::expected<std::unordered_map<std::string, contracts::FactSet>, std::string>
callback_annotations(const Decl *decl, bool on_function, const ASTContext &context) {
	auto stated = contract_annotations(decl, on_function, context, "callback");
	if (!stated) {
		return std::unexpected(stated.error());
	}

	std::unordered_map<std::string, contracts::FactSet> out;
	for (const ContractAnnotation &item : *stated) {
		auto facts = parse_callback_facts(item.facts);
		if (!facts) {
			return std::unexpected("annotation '" + item.annotation + "': " + facts.error());
		}

		contracts::overlay(out[item.key], *facts);
	}

	return out;
}

} // namespace xport::ast
