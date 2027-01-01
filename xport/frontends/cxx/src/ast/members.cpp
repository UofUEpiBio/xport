#include "lowering.hpp"

#include "annotations.hpp"
#include "declarations.hpp"

#include <clang/AST/CXXInheritance.h>

#include <algorithm>

namespace xport::ast {

void Lowering::add_getter_and_setter(const FieldDecl *field, int class_index, const std::vector<std::string> &scope) {
	const Location where = locate(field);
	Function getter;
	getter.name = field->getNameAsString();
	getter.scope = scope;
	getter.kind = FunctionKind::Getter;
	getter.owner = class_index;
	getter.where = where;
	auto directives = directives_for(field, getter.qualified_name());
	if (!directives || ignored(*directives)) {
		return;
	}

	const QualType type = field->getType();
	if (type->isReferenceType() || type->isArrayType() || field->isBitField()) {
		skip(getter.qualified_name(), where, "field: a reference, array or bit-field member is not supported");
		return;
	}

	auto on_field = pointer_annotations(field, false, *context_);
	if (!on_field) {
		skip(getter.qualified_name(), where, "field: " + on_field.error());
		return;
	}

	Suspended restore(context_signature_);
	context_signature_.active = true;
	context_signature_.declaration = getter.qualified_name();
	context_signature_.instance = where.file + ":" + std::to_string(where.line);
	context_signature_.scope = scope;
	context_signature_.function = FunctionClass::Getter;
	context_signature_.directives = &*directives;
	context_signature_.parameter = "return";
	context_signature_.input = false;
	context_signature_.has_object = true;
	for (auto &[key, facts] : *on_field) {
		context_signature_.inline_facts["return" + key] = facts;
	}

	auto callbacks_on_field = callback_annotations(field, false, *context_);
	if (!callbacks_on_field) {
		skip(getter.qualified_name(), where, "field: " + callbacks_on_field.error());
		return;
	}

	for (auto &[key, facts] : *callbacks_on_field) {
		context_signature_.inline_callbacks["return" + key] = facts;
	}

	auto use = lower_use(type.getUnqualifiedType());
	if (!use) {
		if (use.error().contains("xport directive:")) {
			directive_error(field, getter.qualified_name(), use.error());
		} else {
			skip(getter.qualified_name(), where, "field: " + use.error());
		}

		return;
	}

	if (use->form == Form::UniquePtr) {
		skip(getter.qualified_name(), where, "field: a unique_ptr member is not supported");
		return;
	}

	// Class-valued fields borrow the object inside the receiver.
	const bool is_class =
	    out_.types[static_cast<size_t>(use->type)].kind == Kind::Class && use->form == Form::Value;
	if (is_class) {
		use->form = type.isConstQualified() ? Form::ConstLRef : Form::LRef;
	}

	getter.ret = *use;
	if (auto stated = resolve_callable_use(getter.ret); !stated) {
		skip(getter.qualified_name(), where, "field: " + stated.error());
		return;
	}

	if (!first_sighting(getter) || !apply(field, getter, *directives)) {
		return;
	}

	out_.functions.push_back(std::move(getter));
	if (type.isConstQualified() || contains_view(use->type) || contains_pointer(use->type) ||
	    (out_.types[static_cast<size_t>(use->type)].kind != Kind::Class && type->isPointerType())) {
		return;
	}

	if (is_class) {
		auto *record = type->getAsCXXRecordDecl()->getDefinition();
		sema_->ForceDeclarationOfImplicitMembers(record);
		const bool assignable = std::ranges::any_of(record->methods(), [](const CXXMethodDecl *method) {
			return method->isCopyAssignmentOperator() && method->getAccess() == AS_public &&
			       !method->isDeleted() && method->getRefQualifier() != RQ_RValue &&
			       method->getParamDecl(0)->getType().getNonReferenceType().isConstQualified();
		});

		if (!assignable) {
			return;
		}

		use->form = Form::ConstLRef;
	}

	Function setter;
	setter.name = field->getNameAsString();
	setter.scope = scope;
	setter.kind = FunctionKind::Setter;
	setter.owner = class_index;
	setter.where = where;
	setter.ret.type = *unit();
	setter.ret.display = "void";
	Parameter value;
	value.name = "value";
	value.use = *use;
	setter.params.push_back(std::move(value));
	// Record the setter for the audit. Its input is copied into the field.
	pointer_contracts_.note_fixed(setter.qualified_name(),
				      setter.where.file + ":" + std::to_string(setter.where.line), "value", "");
	Directives setter_directives;
	if (auto rename = directives->find({DirectiveKey::Rename, ""}); rename != directives->end()) {
		setter_directives.insert(*rename);
	}

	if (apply(field, setter, setter_directives)) {
		out_.functions.push_back(std::move(setter));
	}
}

bool Lowering::contains_pointer(int type) const {
	const Type &t = out_.types[static_cast<size_t>(type)];
	return t.kind == Kind::Pointer || std::ranges::any_of(t.args, [&](int a) { return contains_pointer(a); });
}

bool Lowering::contains_view(int type) const {
	const Type &t = out_.types[static_cast<size_t>(type)];
	if (t.view || t.kind == Kind::Callback) {
		return true;
	}

	return std::ranges::any_of(t.args, [&](int a) { return contains_view(a); });
}

std::vector<VirtualOverride> Lowering::virtual_overrides(const CXXRecordDecl *rd) {
	if (rd->hasAttr<FinalAttr>() || rd->getNumVBases() != 0 || !rd->getDestructor()->isVirtual()) {
		return {};
	}

	std::unordered_map<std::string, size_t> counts;
	for (const auto *method : rd->methods()) {
		if (method->isVirtual()) {
			++counts[method->getNameAsString()];
		}
	}

	std::vector<VirtualOverride> overrides;
	std::set<const CXXMethodDecl *> implemented;
	for (const auto *method : rd->methods()) {
		if (!method->isVirtual() || isa<CXXDestructorDecl>(method) || method->isImplicit()) {
			continue;
		}

		const std::string name = method->getNameAsString();
		const auto *signature = method->getType()->getAs<FunctionProtoType>();
		if (method->hasAttr<FinalAttr>() || method->isDeleted()) {
			continue;
		}

		if (method->getAccess() != AS_public || method->isOverloadedOperator() || method->isVolatile() ||
		    method->getRefQualifier() == RQ_RValue || counts[name] != 1 || signature == nullptr ||
		    is_nothrow(method)) {
			continue;
		}

		auto type = lower_callback(signature, name);
		if (type) {
			overrides.push_back({name, *type, method->isPureVirtual(), method->isConst(),
					     method->getRefQualifier() == RQ_LValue});

			implemented.insert(method->getCanonicalDecl());
		}
	}

	if (rd->isAbstract()) {
		CXXFinalOverriderMap final_overriders;
		rd->getFinalOverriders(final_overriders);
		for (const auto &[method, subobjects] : final_overriders) {
			for (const auto &[subobject, methods] : subobjects) {
				for (const auto &entry : methods) {
					if (entry.Method->isPureVirtual() &&
					    !implemented.contains(entry.Method->getCanonicalDecl())) {
						return {};
					}
				}
			}
		}
	}

	return overrides;
}

void Lowering::collect_bases(const CXXRecordDecl *record, int index) {
	const auto id_of = [&](const CXXRecordDecl *base) -> int {
		auto type = register_record(base);
		if (!type || out_.types[static_cast<size_t>(*type)].kind != Kind::Class) {
			return -1;
		}

		return out_.types[static_cast<size_t>(*type)].decl;
	};

	std::set<const CXXRecordDecl *> seen;
	std::vector<const CXXRecordDecl *> pending;
	std::vector<int> direct, upcasts;
	const auto visit_bases = [&](const CXXRecordDecl *derived) {
		for (const auto &base : derived->bases()) {
			if (base.getAccessSpecifier() != AS_public) {
				continue;
			}

			const auto *decl = base.getType()->getAsCXXRecordDecl();
			if (decl == nullptr || (decl = decl->getDefinition()) == nullptr) {
				continue;
			}

			if (derived == record) {
				if (const int id = id_of(decl); id >= 0) {
					direct.push_back(id);
				}
			}

			if (seen.insert(decl).second) {
				pending.push_back(decl);
			}
		}
	};

	visit_bases(record);
	for (size_t i = 0; i < pending.size(); i++) {
		const auto *base = pending[i];
		CXXBasePaths paths;
		const auto type = context_->getCanonicalType(context_->getCanonicalTagType(base));
		if (record->isDerivedFrom(base, paths) && !paths.isAmbiguous(type) &&
		    std::ranges::any_of(paths, [](const auto &path) { return path.Access == AS_public; })) {
			if (const int id = id_of(base); id >= 0) {
				upcasts.push_back(id);
			}
		}

		visit_bases(base);
	}

	out_.classes[static_cast<size_t>(index)].bases = std::move(direct);
	out_.classes[static_cast<size_t>(index)].upcasts = std::move(upcasts);
}

void Lowering::extract_members(const CXXRecordDecl *rd, int class_index) {
	collect_bases(rd, class_index);
	out_.classes[static_cast<size_t>(class_index)].overrides = virtual_overrides(rd);
	const ClassDecl cls = out_.classes[static_cast<size_t>(class_index)];
	std::vector<std::string> scope = cls.scope;
	scope.push_back(cls.name);
	for (const CXXConstructorDecl *ctor : rd->ctors()) {
		if (ctor->isCopyOrMoveConstructor() || ctor->isInheritingConstructor() || ctor->isDeleted() ||
		    ctor->getAccess() == AS_private) {
			continue;
		}

		if (ctor->isVariadic() || ctor->isConsteval() || ctor->getDescribedFunctionTemplate() != nullptr) {
			unsupported_function(ctor, cls.qualified_name() + "::new",
					     "variadic, consteval or templated constructor");
			continue;
		}

		Function f;
		f.name = "new";
		f.scope = scope;
		f.kind = FunctionKind::Ctor;
		f.owner = class_index;
		TypeUse result;
		result.type = class_types_[static_cast<size_t>(class_index)];
		result.form = Form::UniquePtr;
		result.display = cls.name;
		if (!rd->isAbstract() && ctor->getAccess() == AS_public) {
			add_member(ctor, f, result);
		}

		if (!cls.overrides.empty()) {
			f.name = "new_with_overrides";
			f.override_constructor = true;
			add_member(ctor, std::move(f), std::move(result));
		}
	}

	for (const CXXMethodDecl *method : rd->methods()) {
		if (isa<CXXConstructorDecl>(method) || isa<CXXDestructorDecl>(method) || method->isImplicit() ||
		    method->getAccess() != AS_public || method->isDeleted() || method->isCopyAssignmentOperator() ||
		    method->isMoveAssignmentOperator()) {
			continue;
		}

		const std::string native_name = cls.qualified_name() + "::" + method->getNameAsString();
		if (method->getDescribedFunctionTemplate() != nullptr) {
			continue;
		}

		Function f;
		f.name = method->getNameAsString();
		if (const auto *conversion = dyn_cast<CXXConversionDecl>(method)) {
			const QualType target = conversion->getConversionType().getCanonicalType();
			if (!target->isBuiltinType()) {
				unsupported_function(method, native_name, "conversion to a non-builtin type");
				continue;
			}

			const std::string name = target.getAsString(policy());
			f.native_name = "operator " + name;
			f.name = "as_" + name;
			std::ranges::replace(f.name, ' ', '_');
		} else if (method->isOverloadedOperator()) {
			f.native_name = f.name;
			f.name = operator_name(method);
			if (f.name.empty()) {
				unsupported_function(method, native_name, "unsupported operator");
				continue;
			}
		}

		f.scope = scope;
		f.owner = class_index;
		if (method->isVariadic()) {
			unsupported_function(method, f.qualified_name(), "variadic");
			continue;
		}

		if (method->isStatic()) {
			f.kind = FunctionKind::Free; // static: scoped by its class
			f.native_owner = cls.cxx;
			f.owner = -1;
		} else {
			f.kind = FunctionKind::Method;
			f.const_method = method->isConst();
		}

		add_member(method, std::move(f));
	}

	for (const Decl *decl : rd->decls()) {
		const auto *pattern = dyn_cast<FunctionTemplateDecl>(decl);
		if (!pattern || pattern->getAccess() != AS_public ||
		    configured_functions_.contains(pattern->getCanonicalDecl())) {
			continue;
		}

		const auto *member = pattern->getTemplatedDecl();
		const auto local = isa<CXXConstructorDecl>(member) ? "new" : member->getNameAsString();
		unsupported_function(member, cls.qualified_name() + "::" + local, "method template");
	}

	for (const FieldDecl *field : rd->fields()) {
		if (field->getAccess() == AS_public) {
			add_getter_and_setter(field, class_index, scope);
		}
	}
}

void Lowering::begin(ASTContext &context, Sema &sema) {
	context_ = &context;
	sema_ = &sema;
	for (Decl *top : context.getTranslationUnitDecl()->decls()) {
		const auto *xport = dyn_cast<NamespaceDecl>(top);
		if (xport == nullptr || xport->getName() != "xport") {
			continue;
		}

		for (Decl *member : xport->decls()) {
			if (auto *adapt = dyn_cast<ClassTemplateDecl>(member); adapt && adapt->getName() == "adapt") {
				adapt_template_ = adapt;
			}
		}
	}
}

void Lowering::drain_classes() {
	while (!pending_.empty()) {
		auto [rd, index] = pending_.back();
		pending_.pop_back();
		extract_members(rd, index);
	}
}

} // namespace xport::ast
