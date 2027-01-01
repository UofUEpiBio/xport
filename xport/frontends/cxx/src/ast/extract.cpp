#include "extract.hpp"

#include <clang/AST/ASTConsumer.h>
#include <clang/AST/RecursiveASTVisitor.h>
#include <clang/Frontend/CompilerInstance.h>
#include <clang/Frontend/FrontendAction.h>
#include <clang/Tooling/ArgumentsAdjusters.h>
#include <clang/Tooling/CompilationDatabase.h>
#include <clang/Tooling/JSONCompilationDatabase.h>
#include <clang/Tooling/Tooling.h>

#include <algorithm>
#include <cstdio>
#include <cstdlib>
#include <set>
#include <unordered_map>

#include "declarations.hpp"
#include "lowering.hpp"
#include "provider_header.hpp"

namespace xport::ast {

namespace {

class Collector : public RecursiveASTVisitor<Collector> {
	ASTContext &context_;
	Lowering &lowering_;
	std::set<const FunctionDecl *> seen_functions_;

public:
	Collector(ASTContext &context, Lowering &lowering) : context_(context), lowering_(lowering) {}

	bool VisitCXXRecordDecl(CXXRecordDecl *rd) {
		if (rd->isImplicit() || isa<ClassTemplateSpecializationDecl>(rd) ||
		    !rd->isThisDeclarationADefinition() || rd->isLocalClass() ||
		    context_.getSourceManager().isInSystemHeader(rd->getLocation())) {
			return true;
		}

		lowering_.note_class(rd);
		return true;
	}

	bool VisitEnumDecl(clang::EnumDecl *decl) {
		if (decl->isThisDeclarationADefinition() && decl->getIdentifier() != nullptr &&
		    !context_.getSourceManager().isInSystemHeader(decl->getLocation())) {
			lowering_.note_enum(decl);
		}

		return true;
	}

	bool VisitFunctionDecl(FunctionDecl *fd) {
		const SourceManager &sm = context_.getSourceManager();
		// A namespace declaration can follow a friend declaration. Use the
		// first non-friend declaration rather than Clang's canonical declaration.
		if (fd->isImplicit() || isa<CXXMethodDecl>(fd) ||
		    (fd->getTemplatedKind() != FunctionDecl::TK_NonTemplate &&
		     fd->getDescribedFunctionTemplate() == nullptr) ||
		    sm.isInSystemHeader(fd->getLocation()) || fd->getFriendObjectKind() != Decl::FOK_None) {
			return true;
		}

		if (seen_functions_.insert(fd->getCanonicalDecl()).second) {
			lowering_.add_free_function(fd);
		}

		return true;
	}
};

class Consumer : public ASTConsumer {
	CompilerInstance &compiler_;
	Lowering &lowering_;

public:
	Consumer(CompilerInstance &compiler, Lowering &lowering) : compiler_(compiler), lowering_(lowering) {}
	void HandleTranslationUnit(ASTContext &context) override {
		lowering_.begin(context, compiler_.getSema());
		lowering_.configure_templates(context.getTranslationUnitDecl());
		Collector(context, lowering_).TraverseDecl(context.getTranslationUnitDecl());
		lowering_.drain_classes();
	}
};

class Action : public ASTFrontendAction {
	Lowering &lowering_;

public:
	explicit Action(Lowering &lowering) : lowering_(lowering) {}
	std::unique_ptr<ASTConsumer> CreateASTConsumer(CompilerInstance &compiler, llvm::StringRef) override {
		return std::make_unique<Consumer>(compiler, lowering_);
	}
};

class Factory : public tooling::FrontendActionFactory {
	Lowering &lowering_;

public:
	explicit Factory(Lowering &lowering) : lowering_(lowering) {}
	std::unique_ptr<FrontendAction> create() override { return std::make_unique<Action>(lowering_); }
};

#if defined(__APPLE__)
bool has_flag(const std::vector<std::string> &flags, std::string_view name) {
	for (const std::string &f : flags) {
		if (f == name || f.starts_with(std::string(name) + "=")) {
			return true;
		}
	}

	return false;
}

// libc++ needs the OS's C headers, which macOS only ships in an SDK. With
// no SDKROOT and no -isysroot, ask the OS.
std::string find_sdk() {
	if (const char *sdk = std::getenv("SDKROOT"); sdk != nullptr && *sdk != '\0') {
		return {};
	}

	std::string out;
	if (FILE *pipe = popen("xcrun --show-sdk-path 2>/dev/null", "r")) {
		char buf[512];
		while (std::fgets(buf, sizeof buf, pipe) != nullptr) {
			out += buf;
		}

		pclose(pipe);
	}

	while (!out.empty() && (out.back() == '\n' || out.back() == '\r')) {
		out.pop_back();
	}

	return out;
}
#endif

} // namespace

static void export_record_names(Extraction &model) {
	std::unordered_map<std::string, std::string> renamed;
	auto native_name = [](const auto &record) {
		auto parts = record.scope;
		parts.push_back(record.name);
		return join(parts, "::");
	};

	auto remember = [&](const auto &records) {
		for (const auto &r : records) {
			if (!r.exported_as.name.empty()) {
				renamed.emplace(native_name(r), r.exported_as.name);
			}
		}
	};

	remember(model.classes);
	remember(model.structs);
	auto export_scope = [&](std::vector<std::string> &scope) {
		std::string prefix;
		for (std::string &segment : scope) {
			if (!prefix.empty()) {
				prefix += "::";
			}

			prefix += segment;
			if (auto at = renamed.find(prefix); at != renamed.end()) {
				segment = at->second;
			}
		}
	};

	for (Function &f : model.functions) {
		auto native = f.scope;
		auto original = f.qualified_name();
		export_scope(f.scope);
		if (native != f.scope) {
			if (f.native_qualified_name.empty()) {
				f.native_qualified_name = std::move(original);
			}
		}
	}

	auto apply_names = [&](auto &records) {
		for (auto &r : records) {
			export_scope(r.scope);
			if (!r.exported_as.name.empty()) {
				r.name = r.exported_as.name;
			}
		}
	};

	apply_names(model.enums);
	apply_names(model.structs);
	apply_names(model.classes);
}

static std::expected<std::string, std::string>
build_instantiation_source(const std::string &header, const std::vector<Instantiation> &instantiations) {
	if (header.find_first_of("\"\r\n") != std::string::npos) {
		return std::unexpected("the input header path cannot be written in a template translation unit");
	}

	std::string source = "#include \"" + header + "\"\n";
	for (size_t i = 0; i < instantiations.size(); i++) {
		const auto &entry = instantiations[i];
		const std::string alias = "__xport_instantiation_" + std::to_string(i);
		if (entry.function_template) {
			source += "static constexpr auto " + alias + " = &" + entry.concrete + ";\n";
		} else {
			source += "template class " + entry.concrete + ";\n";
			source += "using " + alias + " = " + entry.concrete + ";\n";
		}
	}

	return source;
}

std::expected<Extraction, std::string> extract(const Options &options) {
	if (!options.header_mode && !options.instantiations.empty()) {
		return std::unexpected("[[instantiate]] requires input.header");
	}

	std::string template_source;
	const std::string template_path = "/__xport_instantiations__.hpp";
	std::unique_ptr<tooling::CompilationDatabase> database;
	std::vector<std::string> sources;
	std::vector<std::string> flags = options.flags;

	// TODO(liv): developer stubbing
	if (options.header_mode) {
		flags.insert(flags.begin(), {"-x", "c++-header"});

#if defined(__APPLE__)
		if (!has_flag(flags, "-isysroot")) {
			if (const std::string sdk = find_sdk(); !sdk.empty()) {
				flags.insert(flags.end(), {"-isysroot", sdk});
			}
		}
#endif

		database = std::make_unique<tooling::FixedCompilationDatabase>(".", flags);
		sources = {options.input};
		if (!options.instantiations.empty()) {
			auto source = build_instantiation_source(options.input, options.instantiations);
			if (!source) {
				return std::unexpected(source.error());
			}

			template_source = std::move(*source);
			sources = {template_path};
		}
	} else {
		std::string error;
		database = tooling::JSONCompilationDatabase::loadFromFile(options.input, error,
									  tooling::JSONCommandLineSyntax::AutoDetect);
		if (!database) {
			return std::unexpected("cannot load " + options.input + ": " + error);
		}

		sources = database->getAllFiles();
		if (sources.empty()) {
			return std::unexpected(options.input + " lists no files");
		}
	}

	// Keep the provider's explicit include paths ahead of the bundled header.
	const std::string provider_include = "/__xport_provider_include__";
	const std::string provider_header_path = provider_include + "/xport.h";
	tooling::ClangTool tool(*database, sources);
	tool.mapVirtualFile(provider_header_path, xport_provider_header);
	if (!template_source.empty()) {
		tool.mapVirtualFile(template_path, template_source);
	}

	tool.appendArgumentsAdjuster(
	    tooling::getInsertArgumentAdjuster({"-isystem", provider_include}, tooling::ArgumentInsertPosition::END));
	// The adapters xport ships, such as std::vector's, apply whether or not the header includes them.
	tool.appendArgumentsAdjuster(tooling::getInsertArgumentAdjuster({"-include", provider_header_path},
									tooling::ArgumentInsertPosition::END));
	const std::string prefix = XPORT_LLVM_PREFIX;
	tool.appendArgumentsAdjuster(tooling::getInsertArgumentAdjuster(
	    {"-std=c++23", "-DXPORT_PARSING=1", "-fparse-all-comments", "-nostdinc++", "-isystem",
	     prefix + "/include/c++/v1", "-resource-dir", XPORT_RESOURCE_DIR},
	    tooling::ArgumentInsertPosition::BEGIN));

	Extraction extraction;
	auto pointer_contracts =
	    PointerContractResolver::make({options.pointer_facts, options.pointer_rules, options.profile});
	if (!pointer_contracts) {
		return std::unexpected(pointer_contracts.error());
	}

	auto callback_contracts = CallbackContractResolver::make(options.callback_facts);
	if (!callback_contracts) {
		return std::unexpected(callback_contracts.error());
	}

	auto ownership = OwnershipResolver::make({options.ownership_facts, options.ownership_rules, options.profile});
	if (!ownership) {
		return std::unexpected(ownership.error());
	}

	auto direction = DirectionResolver::make(options.direction_facts, options.direction_rules, options.profile);
	if (!direction) {
		return std::unexpected(direction.error());
	}

	auto consume = ConsumeResolver::make(options.consume_facts, options.consume_rules, options.profile);
	if (!consume) {
		return std::unexpected(consume.error());
	}

	auto exception = ExceptionResolver::make(options.exception_facts, options.exception_rules, options.profile);
	if (!exception) {
		return std::unexpected(exception.error());
	}

	Lowering lowering(options, extraction, std::move(*pointer_contracts), std::move(*callback_contracts),
			  std::move(*ownership), std::move(*direction), std::move(*consume), std::move(*exception));
	Factory factory(lowering);
	if (tool.run(&factory) != 0) {
		return std::unexpected("the provider did not parse cleanly");
	}

	for (const std::string &message : lowering.pointer_contracts().unused()) {
		extraction.warnings.push_back({"", "", 0, message});
	}

	for (const std::vector<std::string> &messages : {lowering.ownership().unused(), lowering.direction().unused(),
							 lowering.consume().unused(), lowering.exception().unused()}) {
		for (const std::string &message : messages) {
			extraction.warnings.push_back({"", "", 0, message});
		}
	}

	for (const std::string &message : lowering.callback_contracts().unused()) {
		extraction.warnings.push_back({"", "", 0, message});
	}

	if (auto audited = lowering.callback_contracts().audit(extraction); !audited) {
		return std::unexpected(audited.error());
	}

	if (auto audited = lowering.pointer_contracts().audit(extraction); !audited) {
		return std::unexpected(audited.error());
	}

	export_record_names(extraction);
	return extraction;
}

} // namespace xport::ast
