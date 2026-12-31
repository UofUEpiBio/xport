#include "lowering.hpp"

#include "annotations.hpp"
#include "declarations.hpp"
#include "evidence.hpp"

#include <clang/AST/ExprCXX.h>
#include <clang/AST/RecursiveASTVisitor.h>

#include <algorithm>

namespace xport::ast {

namespace {

class ThrowFinder : public RecursiveASTVisitor<ThrowFinder> {
public:
	std::vector<QualType> thrown;
	bool VisitCXXThrowExpr(CXXThrowExpr *expr) {
		if (const Expr *sub = expr->getSubExpr()) { // `throw;` rethrows something already caught
			thrown.push_back(sub->getType().getNonReferenceType().getUnqualifiedType());
		}

		return true;
	}
};

unsigned depth(const CXXRecordDecl *rd) {
	unsigned out = 0;
	if (rd->hasDefinition()) {
		for (const CXXBaseSpecifier &base : rd->bases()) {
			if (const CXXRecordDecl *b = base.getType()->getAsCXXRecordDecl()) {
				out = std::max(out, depth(b) + 1);
			}
		}
	}

	return out;
}

bool is_standard_exception(const CXXRecordDecl *rd) {
	if (std_name(rd) == "std::exception") {
		return true;
	}

	return rd->hasDefinition() && std::ranges::any_of(rd->bases(), [](const CXXBaseSpecifier &base) {
		       const auto *parent = base.getType()->getAsCXXRecordDecl();
		       return base.getAccessSpecifier() == AS_public && parent != nullptr &&
			      is_standard_exception(parent);
	       });
}

bool externally_nameable(const CXXRecordDecl *rd) {
	for (const DeclContext *dc = rd; const auto *record = dyn_cast<CXXRecordDecl>(dc); dc = dc->getParent()) {
		if (record->getAccess() == AS_private || record->getAccess() == AS_protected ||
		    isa<ClassTemplateSpecializationDecl>(record)) {
			return false;
		}
	}

	return true;
}

} // namespace

bool Lowering::is_nothrow(const FunctionDecl *fd) {
	const auto *prototype = fd->getType()->getAs<FunctionProtoType>();
	if (prototype == nullptr) {
		return false;
	}

	// Implicit and defaulted functions start unevaluated, and isNothrow is undefined on those.
	prototype = sema_->ResolveExceptionSpec(fd->getLocation(), prototype);
	return prototype != nullptr && prototype->isNothrow();
}

std::vector<Thrown> Lowering::thrown_types(const FunctionDecl *fd) {
	const auto *prototype = fd->getType()->getAs<FunctionProtoType>();
	ThrowFinder finder;
	if (prototype != nullptr) {
		for (QualType type : prototype->exceptions()) {
			finder.thrown.push_back(type.getNonReferenceType().getUnqualifiedType());
		}
	}

	const FunctionDecl *definition = nullptr;
	if (fd->hasBody(definition) && definition != nullptr) {
		finder.TraverseStmt(definition->getBody());
	}

	std::vector<std::pair<unsigned, Thrown>> found;
	std::set<std::string> seen;
	for (const QualType &type : finder.thrown) {
		const auto *rd = type->getAsCXXRecordDecl();
		if (rd == nullptr || !is_standard_exception(rd) || !externally_nameable(rd)) {
			continue;
		}

		auto parts = name_parts(rd);
		if (!parts || parts->back().empty()) {
			continue;
		}

		const std::string name = join(*parts, "::");
		Thrown one{name, "::" + name};
		if (seen.insert(one.cxx).second) {
			found.emplace_back(depth(rd), std::move(one));
		}
	}

	std::ranges::stable_sort(found, [](const auto &a, const auto &b) { return a.first > b.first; });
	std::vector<Thrown> out;
	for (auto &entry : found) {
		out.push_back(std::move(entry.second));
	}

	return out;
}

std::expected<void, std::string> Lowering::lower_signature(const FunctionDecl *fd, Function &f,
							   const Directives &directives) {
	const auto *method = dyn_cast<CXXMethodDecl>(fd);
	const bool member = method != nullptr && !method->isStatic() && !isa<CXXConstructorDecl>(method);
	if (member && (method->isVolatile() || method->getRefQualifier() == RQ_RValue || method->isConsteval())) {
		return std::unexpected("a volatile, rvalue-qualified or consteval method");
	}

	PrintingPolicy signature_policy = policy();
	signature_policy.FullyQualifiedName = true;
	std::vector<std::string> native_params;
	for (const ParmVarDecl *param : fd->parameters()) {
		native_params.push_back(
		    param->getType().getCanonicalType().getUnqualifiedType().getAsString(signature_policy));
	}

	if (!isa<CXXConstructorDecl>(fd)) {
		const std::string owner = member ? out_.classes[static_cast<size_t>(f.owner)].cxx + "::" : "";
		f.pointer_type = fd->getReturnType().getCanonicalType().getAsString(signature_policy) + " (" + owner +
				 "*)(" + join(native_params, ", ") + ")";
		if (member && method->isConst()) {
			f.pointer_type += " const";
		}

		if (member && method->getRefQualifier() == RQ_LValue) {
			f.pointer_type += " &";
		}
	}

	auto requests_nullable = [&](const std::string &target) {
		auto directive = directives.find({DirectiveKey::Nullable, target});
		return directive != directives.end() && directive->second.value == "true";
	};

	if (requests_nullable("") &&
	    fd->getReturnType()->getNullability() == std::optional<NullabilityKind>(NullabilityKind::NonNull)) {
		return std::unexpected("xport directive: nullable=true contradicts the "
				       "non-null result declaration");
	}

	SignatureContext signature;
	signature.active = true;
	signature.directives = &directives;
	signature.declaration = f.qualified_name();
	signature.has_object = member || isa<CXXConstructorDecl>(fd);
	signature.function = isa<CXXConstructorDecl>(fd) ? FunctionClass::Ctor
			     : member			 ? FunctionClass::Method
			     : method != nullptr	 ? FunctionClass::Static
							 : FunctionClass::Free;
	signature.instance = f.where.file + ":" + std::to_string(f.where.line);
	signature.scope = f.scope;
	for (unsigned i = 0; i < fd->getNumParams(); i++) {
		const std::string written = fd->getParamDecl(i)->getNameAsString();
		signature.parameters.push_back(written.empty() ? "arg" + std::to_string(i) : written);
		signature.evidence.push_back(evidence_of(*context_, fd, i));
		if (requests_nullable(signature.parameters.back()) && signature.evidence.back().nonnull) {
			return std::unexpected("xport directive: nullable." + signature.parameters.back() +
					       "=true contradicts the non-null parameter declaration");
		}

		const bool integer = i + 1 < fd->getNumParams() &&
				     fd->getParamDecl(i + 1)->getType()->isIntegerType() &&
				     !fd->getParamDecl(i + 1)->getType()->isBooleanType();
		signature.next_is_integer.push_back(integer);
	}

	auto on_function = pointer_annotations(fd, true, *context_);
	if (!on_function) {
		return std::unexpected(on_function.error());
	}

	signature.inline_facts = std::move(*on_function);
	auto callbacks_on_function = callback_annotations(fd, true, *context_);
	if (!callbacks_on_function) {
		return std::unexpected(callbacks_on_function.error());
	}

	signature.inline_callbacks = std::move(*callbacks_on_function);
	for (unsigned i = 0; i < fd->getNumParams(); i++) {
		auto on_parameter = pointer_annotations(fd->getParamDecl(i), false, *context_);
		if (!on_parameter) {
			return std::unexpected(on_parameter.error());
		}

		for (auto &[key, facts] : *on_parameter) {
			signature.inline_facts[signature.parameters[i] + key].overlay(facts);
		}

		auto callbacks = callback_annotations(fd->getParamDecl(i), false, *context_);
		if (!callbacks) {
			return std::unexpected(callbacks.error());
		}

		for (auto &[key, facts] : *callbacks) {
			contracts::overlay(signature.inline_callbacks[signature.parameters[i] + key], facts);
		}
	}

	Suspended restore(context_signature_);
	context_signature_ = std::move(signature);
	for (unsigned i = 0; i < fd->getNumParams(); i++) {
		const ParmVarDecl *pd = fd->getParamDecl(i);
		context_signature_.parameter = context_signature_.parameters[i];
		context_signature_.self_index = static_cast<int>(i);
		context_signature_.input = true;
		context_signature_.path.clear();
		auto use = lower_use(pd->getType());
		if (!use) {
			// A pointer contract's message already says which parameter.
			return std::unexpected(use.error().starts_with("parameter '")
						   ? use.error()
						   : "parameter " + std::to_string(i) + ": " + use.error());
		}

		Parameter parameter;
		const std::string name = pd->getNameAsString();
		parameter.name = name.empty() ? "arg" + std::to_string(i) : name;
		parameter.use = std::move(*use);
		if (auto stated = resolve_callable_use(parameter.use); !stated) {
			return std::unexpected(stated.error());
		}

		if (out_.types[static_cast<size_t>(parameter.use.type)].kind == Kind::Class) {
			const Form form = parameter.use.form;
			const bool reference = form == Form::LRef || form == Form::ConstLRef;
			if (reference || form == Form::Pointer || form == Form::ConstPointer) {
				PointerSite site = site_here("");
				site.pointee = PointeeClass::Class;
				site.reference = reference;
				site.pointee_const = form == Form::ConstLRef || form == Form::ConstPointer;
				PointerFacts stated;
				if (auto it = context_signature_.inline_facts.find(parameter.name + "#");
				    it != context_signature_.inline_facts.end()) {
					stated = it->second;
				}

				auto reason = pointer_contracts_.resolve_handle(site, stated);
				if (!reason) {
					return std::unexpected(reason.error());
				}

				parameter.use.contract = reason->reason;
				parameter.use.lifetime = reason->lifetime;
			}
		}

		const bool pointer = out_.types[static_cast<size_t>(parameter.use.type)].kind == Kind::Pointer;
		if (parameter.use.form == Form::LRef || pointer) {
			parameter.written_first = written_before_read(fd, i, pointer);
		}

		f.params.push_back(std::move(parameter));
	}

	context_signature_.parameter = "return";
	context_signature_.self_index = -1;
	context_signature_.input = false;
	context_signature_.path.clear();
	auto result = lower_result(fd->getReturnType());
	if (!result) {
		return std::unexpected(result.error().starts_with("result") ? result.error()
									    : "result: " + result.error());
	}

	f.ret = std::move(*result);
	if (auto stated = resolve_callable_use(f.ret); !stated) {
		return std::unexpected(stated.error());
	}

	f.noexcept_declared = is_nothrow(fd);
	if (!f.noexcept_declared) {
		f.throws = thrown_types(fd);
	}

	return {};
}

std::string Lowering::constructor_signature(const Function &f) const {
	if (f.kind != FunctionKind::Ctor) {
		return {};
	}

	std::string out;
	for (const auto &p : f.params) {
		out += ":" + out_.types[static_cast<size_t>(p.use.type)].cxx + "/" +
		       std::to_string(static_cast<int>(p.use.form));
	}

	return out;
}

bool Lowering::first_sighting(const Function &f) {
	const std::string key = f.where.file + ":" + std::to_string(f.where.line) + ":" + f.qualified_name() +
				f.native_name + f.pointer_type + constructor_signature(f) + "/" +
				std::to_string(static_cast<int>(f.kind));
	return seen_functions_.insert(key).second;
}

void Lowering::add_member(const FunctionDecl *fd, Function f, std::optional<TypeUse> result) {
	f.where = locate(fd);
	auto directives = directives_for(fd, f.qualified_name());
	if (!directives || ignored(*directives)) {
		return;
	}

	if (auto lowered = lower_signature(fd, f, *directives); !lowered) {
		if (lowered.error().contains("xport directive:")) {
			directive_error(fd, f.qualified_name(), lowered.error());
		} else {
			skip(f.qualified_name(), f.where, lowered.error());
		}

		return;
	}

	if (result) {
		f.ret = std::move(*result); // the new object, not void
	}

	if (f.override_constructor) {
		for (const auto &entry : out_.classes[static_cast<size_t>(f.owner)].overrides) {
			TypeUse use;
			use.type = entry.callback_type;
			use.display = out_.types[static_cast<size_t>(use.type)].cxx;
			f.params.push_back({".override." + entry.name, std::move(use)});
		}
	}

	if (first_sighting(f) && apply(fd, f, *directives)) {
		out_.functions.push_back(std::move(f));
	}
}

std::string Lowering::operator_name(const FunctionDecl *fn) {
	const auto *method = dyn_cast<CXXMethodDecl>(fn);
	const unsigned arity = fn->getNumParams() + (method != nullptr && !method->isStatic() ? 1 : 0);
	switch (fn->getOverloadedOperator()) {
	case OO_Plus:
		return arity == 1 ? "positive" : "add";
	case OO_Minus:
		return arity == 1 ? "negate" : "subtract";
	case OO_Star:
		return arity == 1 ? "dereference" : arity == 2 ? "multiply" : "";
	case OO_PlusPlus:
		return arity == 1 ? "increment" : "";
	case OO_MinusMinus:
		return arity == 1 ? "decrement" : "";
	case OO_PlusEqual:
		return "add_assign";
	case OO_MinusEqual:
		return "subtract_assign";
	case OO_Slash:
		return "divide";
	case OO_Percent:
		return "modulo";
	case OO_EqualEqual:
		return "equal";
	case OO_ExclaimEqual:
		return "not_equal";
	case OO_Less:
		return "less";
	case OO_LessEqual:
		return "less_equal";
	case OO_Greater:
		return "greater";
	case OO_GreaterEqual:
		return "greater_equal";
	case OO_Exclaim:
		return "logical_not";
	case OO_Subscript:
		return "at";
	case OO_Call:
		return "call";
	default:
		return {};
	}
}

std::string Lowering::template_suffix(const std::string &concrete) {
	size_t depth = 0;
	for (size_t i = concrete.size(); i > 0; --i) {
		if (concrete[i - 1] == '>') {
			++depth;
		} else if (concrete[i - 1] == '<' && depth != 0 && --depth == 0) {
			return concrete.substr(i - 1);
		}
	}

	return {};
}

void Lowering::add_function_instance(const FunctionDecl *fd, const Instantiation &entry) {
	const auto *method = dyn_cast<CXXMethodDecl>(fd);
	if (!method) {
		add_free_function(fd, &entry);
		return;
	}

	auto id = register_record(method->getParent(), true);
	if (!id || out_.types[static_cast<size_t>(*id)].kind != Kind::Class || method->getAccess() != AS_public) {
		directive_error(fd, entry.concrete, "the configured method needs a public exported class");
		return;
	}

	Function f;
	f.owner = out_.types[static_cast<size_t>(*id)].decl;
	const auto &cls = out_.classes[static_cast<size_t>(f.owner)];
	f.scope = cls.scope;
	f.scope.push_back(cls.name);
	f.name = entry.name;
	f.native_name = method->getNameAsString() + template_suffix(entry.concrete);
	f.kind = FunctionKind::Method;
	f.const_method = method->isConst();
	if (method->isStatic()) {
		f.kind = FunctionKind::Free;
		f.native_owner = cls.cxx;
		f.owner = -1;
	}

	add_member(method, std::move(f));
}

void Lowering::configure_templates(TranslationUnitDecl *unit) {
	specializations_.clear();
	configured_functions_.clear();
	std::vector<const CXXRecordDecl *> records(options_.instantiations.size());
	std::vector<const FunctionDecl *> functions(options_.instantiations.size());
	for (const Decl *decl : unit->decls()) {
		const auto *named = dyn_cast<NamedDecl>(decl);
		const auto *alias = dyn_cast<TypeAliasDecl>(decl);
		const auto *binding = dyn_cast<VarDecl>(decl);
		if (named == nullptr || (!alias && !binding) || !named->getIdentifier() ||
		    !named->getName().starts_with("__xport_instantiation_")) {
			continue;
		}

		unsigned index = 0;
		if (named->getName().drop_front(sizeof("__xport_instantiation_") - 1).getAsInteger(10, index) ||
		    index >= options_.instantiations.size()) {
			continue;
		}

		const auto &entry = options_.instantiations[index];
		if (entry.function_template) {
			const auto *address = binding && binding->hasInit()
						  ? dyn_cast<UnaryOperator>(binding->getInit()->IgnoreParenImpCasts())
						  : nullptr;
			const auto *ref = address && address->getOpcode() == UO_AddrOf
					      ? dyn_cast<DeclRefExpr>(address->getSubExpr()->IgnoreParenImpCasts())
					      : nullptr;
			const auto *fn = ref ? dyn_cast<FunctionDecl>(ref->getDecl()) : nullptr;
			if (fn && fn->getPrimaryTemplate()) {
				functions[index] = fn;
				configured_functions_.insert(fn->getPrimaryTemplate()->getCanonicalDecl());
			}

			continue;
		}

		const auto *spec = alias ? dyn_cast_or_null<ClassTemplateSpecializationDecl>(
					       alias->getUnderlyingType()->getAsCXXRecordDecl())
					 : nullptr;
		if (spec != nullptr) {
			auto [_, inserted] = specializations_.emplace(spec->getCanonicalDecl(), entry);
			if (inserted) {
				records[index] = spec;
			}
		}
	}

	for (size_t i = 0; i < records.size(); i++) {
		if (options_.instantiations[i].function_template) {
			if (functions[i] == nullptr) {
				auto &diagnostics = context_->getDiagnostics();
				diagnostics.Report(diagnostics.getCustomDiagID(DiagnosticsEngine::Error, "%0"))
				    << ("not a function-template specialization: " +
					options_.instantiations[i].concrete);
			}

			continue;
		}

		const auto result =
		    records[i] != nullptr
			? register_record(records[i], true)
			: std::expected<int, std::string>(std::unexpected("invalid or repeated specialization"));
		if (!result) {
			auto &diagnostics = context_->getDiagnostics();
			diagnostics.Report(diagnostics.getCustomDiagID(DiagnosticsEngine::Error, "%0"))
			    << ("configured specialization " + options_.instantiations[i].concrete + ": " +
				result.error());
		}
	}

	for (size_t i = 0; i < functions.size(); ++i) {
		if (functions[i] != nullptr) {
			add_function_instance(functions[i], options_.instantiations[i]);
		}
	}
}

void Lowering::add_free_function(const FunctionDecl *fd, const Instantiation *instantiation) {
	Function f;
	f.name = fd->getNameAsString();
	bool internal = false;
	for (const DeclContext *dc = fd->getDeclContext(); dc != nullptr; dc = dc->getParent()) {
		if (const auto *ns = dyn_cast<NamespaceDecl>(dc)) {
			if (ns->isAnonymousNamespace()) {
				internal = true;
			} else if (!ns->isInline()) {
				f.scope.insert(f.scope.begin(), ns->getNameAsString());
			}
		} else if (!isa<TranslationUnitDecl>(dc) && !isa<LinkageSpecDecl>(dc)) {
			return; // declared inside a class or function
		}
	}

	f.where = locate(fd);
	if (internal || fd->getStorageClass() == SC_Static) {
		skip(f.qualified_name(), f.where, "internal linkage", true);
		return;
	}

	if (auto why = refuse(fd, f.where)) {
		skip(f.qualified_name(), f.where, *why, true);
		return;
	}

	if (const auto *pattern = fd->getDescribedFunctionTemplate()) {
		if (!configured_functions_.contains(pattern->getCanonicalDecl())) {
			unsupported_function(fd, f.qualified_name(), "function template");
		}

		return;
	}

	if (instantiation != nullptr) {
		f.native_name = f.name + template_suffix(instantiation->concrete);
		f.name = instantiation->name;
	} else if (fd->isOverloadedOperator()) {
		const std::string native_name = f.qualified_name();
		f.native_name = f.name;
		f.name = operator_name(fd);
		if (f.name.empty()) {
			unsupported_function(fd, native_name, "unsupported operator");
			return;
		}
	}

	if (fd->isDeleted()) {
		return;
	}

	if (fd->isVariadic() || fd->isConsteval()) {
		unsupported_function(fd, f.qualified_name(), "variadic or consteval");
		return;
	}

	add_member(fd, std::move(f));
}

} // namespace xport::ast
