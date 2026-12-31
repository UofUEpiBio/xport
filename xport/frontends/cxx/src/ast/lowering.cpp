#include "lowering.hpp"

#include "annotations.hpp"
#include "declarations.hpp"
#include "paths.hpp"

#include <clang/Basic/Diagnostic.h>
#include <llvm/Support/FileSystem.h>

#include <algorithm>

namespace xport::ast {

int Lowering::intern(Type type) {
	auto [it, inserted] =
	    type_ids_.emplace(type.cxx + '\x1f' + type.contract_key, static_cast<int>(out_.types.size()));
	if (inserted) {
		out_.types.push_back(std::move(type));
	}

	return it->second;
}

Location Lowering::locate(const Decl *decl) const {
	const SourceLocation loc = sm().getSpellingLoc(decl->getLocation());
	llvm::SmallString<256> real;
	const llvm::StringRef filename = sm().getFilename(loc);
	if (llvm::sys::fs::real_path(filename, real)) {
		real = filename;
	}

	Location out{std::string(real), static_cast<int>(sm().getSpellingLineNumber(loc)), ""};
	if (const RawComment *comment = context_->getRawCommentForAnyRedecl(decl);
	    comment != nullptr && comment->isDocumentation()) {
		auto remaining = comment->getRawText(sm());
		while (!remaining.empty()) {
			auto [line, rest] = remaining.split('\n');
			if (!comment_directive(line)) {
				if (!out.doc.empty()) {
					out.doc += '\n';
				}

				out.doc += line.str();
			}

			remaining = rest;
		}
	}

	return out;
}

void Lowering::directive_error(const Decl *decl, const std::string &name, const std::string &message) const {
	auto &diagnostics = context_->getDiagnostics();
	diagnostics.Report(decl->getLocation(), diagnostics.getCustomDiagID(DiagnosticsEngine::Error, "%0"))
	    << (name + ": " + message);
}

std::optional<Directives> Lowering::directives_for(const Decl *decl, const std::string &name,
						   std::string_view configured_representation) const {
	std::vector<Directive> inlines;
	auto read = [&](const Decl *at, const std::string &target) {
		for (const std::string &annotation : annotation_texts(at, *context_)) {
			llvm::StringRef text = annotation;
			if (!text.consume_front("xport:") || contract_annotation(text.split('=').first.trim())) {
				continue;
			}

			auto parsed = parse_directive(text.str());
			if (parsed && !target.empty()) {
				if (!parsed->target.empty()) {
					parsed = std::unexpected("a parameter annotation already has a target");
				} else {
					parsed->target = target;
					if (auto valid = validate_directive(*parsed); !valid) {
						parsed = std::unexpected(valid.error());
					}
				}
			}

			if (!parsed) {
				directive_error(at, name, parsed.error());
				return false;
			}

			inlines.push_back(std::move(*parsed));
		}

		return true;
	};

	for (const Decl *redecl : decl->redecls()) {
		if (!read(redecl, "")) {
			return std::nullopt;
		}

		if (const auto *signature = dyn_cast<FunctionDecl>(decl)) {
			if (const auto *function = dyn_cast<FunctionDecl>(redecl)) {
				for (unsigned i = 0; i < function->getNumParams(); ++i) {
					auto target = signature->getParamDecl(i)->getNameAsString();
					if (!read(function->getParamDecl(i),
						  target.empty() ? "arg" + std::to_string(i) : target)) {
						return std::nullopt;
					}
				}
			}
		}
	}

	std::string direction_target;
	if (const auto *function = dyn_cast<FunctionDecl>(decl); function && function->getNumParams() == 1) {
		direction_target = function->getParamDecl(0)->getNameAsString();
		if (direction_target.empty()) {
			direction_target = "arg0";
		}
	}

	auto resolve = [&]() {
		if (configured_representation.empty()) {
			return resolve_directives(name, inlines, options_.directives, direction_target);
		}

		auto rules = options_.directives;
		rules.push_back({name,
				 {{DirectiveKey::Representation, "", std::string(configured_representation)}},
				 "frontend.cxx record options"});

		return resolve_directives(name, inlines, rules, direction_target);
	};

	auto resolved = resolve();
	if (!resolved) {
		directive_error(decl, name, resolved.error());
		return std::nullopt;
	}

	return *resolved;
}

ExportName Lowering::exported_name(const Directives &directives) {
	const auto at = directives.find({DirectiveKey::Rename, ""});
	if (at == directives.end()) {
		return {};
	}

	return {at->second.value, at->second.by};
}

bool Lowering::ignored(const Directives &directives) {
	auto at = directives.find({DirectiveKey::Ignore, ""});
	return at != directives.end() && at->second.value == "true";
}

bool Lowering::apply(const Decl *decl, Function &f, const Directives &directives) {
	auto applied = apply_directives(out_, f, directives, infer_contracts_, exception_);
	if (!applied) {
		directive_error(decl, f.qualified_name(), applied.error());
	}

	return applied.has_value();
}

std::optional<std::string> Lowering::refuse(const NamedDecl *decl, const Location &where) const {
	if (sm().isInSystemHeader(decl->getLocation())) {
		return "it is declared in a system header";
	}

	if (!relative_to_roots(where.file, options_.include_roots)) {
		return "it is declared outside the include roots (" + where.file + ")";
	}

	auto parts = name_parts(decl);
	if (!parts) {
		return parts.error();
	}

	for (size_t i = 0; i + 1 < parts->size(); i++) {
		if (std::ranges::contains(options_.exclude_namespaces, (*parts)[i])) {
			return "it is in the excluded namespace " + (*parts)[i];
		}
	}

	return std::nullopt;
}

void Lowering::skip(const std::string &name, const Location &where, std::string reason, bool quiet) {
	out_.skipped.push_back({name, where.file, where.line, std::move(reason), quiet});
}

void Lowering::unsupported_function(const FunctionDecl *fd, const std::string &name, std::string reason) {
	auto directives = directives_for(fd, name);
	if (directives && !ignored(*directives)) {
		skip(name, locate(fd), std::move(reason));
	}
}

} // namespace xport::ast
