#include "lowering.hpp"

#include "declarations.hpp"

#include <clang/Basic/Diagnostic.h>

#include <algorithm>
#include <cstdint>

namespace xport::ast {

std::expected<int, std::string> Lowering::register_enum(const clang::EnumDecl *decl) {
	if (!has_public_access(decl)) {
		return std::unexpected("type is inaccessible outside its enclosing class");
	}

	auto parts = name_parts(decl);
	if (!parts || decl->getName().empty()) {
		return std::unexpected("an unnamed enum cannot be named by consumers");
	}

	const std::string cxx = "::" + join(*parts, "::");
	if (auto it = type_ids_.find(cxx + '\x1f'); it != type_ids_.end()) {
		return it->second;
	}

	if (auto it = failed_.find(cxx); it != failed_.end()) {
		return std::unexpected(it->second);
	}

	auto fail = [&](std::string why) -> std::expected<int, std::string> {
		why = "enum " + cxx.substr(2) + ": " + why;
		failed_[cxx] = why;
		return std::unexpected(why);
	};

	const clang::EnumDecl *definition = decl->getDefinition();
	if (definition == nullptr) {
		return fail("it has no definition here");
	}

	const Location where = locate(definition);
	if (auto why = refuse(definition, where)) {
		return fail(*why);
	}

	auto directives = directives_for(definition, cxx.substr(2));
	if (!directives || ignored(*directives)) {
		return fail("excluded by xport directives");
	}

	for (const auto &[site, directive] : *directives) {
		if (site.first != DirectiveKey::Rename && site.first != DirectiveKey::Ignore) {
			directive_error(definition, cxx.substr(2),
					std::string(directive_name(site.first)) + " does not apply to an enum");
			return fail("invalid enum directive");
		}
	}

	xport::EnumDecl record;
	record.exported_as = exported_name(*directives);
	record.name = parts->back();
	record.scope.assign(parts->begin(), parts->end() - 1);
	record.cxx = cxx;
	record.where = where;
	for (const EnumConstantDecl *constant : definition->enumerators()) {
		const llvm::APSInt &value = constant->getInitVal();
		constexpr int64_t exact_limit = INT64_C(1) << 53;
		const bool out_of_range =
		    value.isUnsigned()
			? value.getActiveBits() > 54 || value.getZExtValue() > static_cast<uint64_t>(exact_limit)
			: value.getSignificantBits() > 55 || value.getSExtValue() < -exact_limit ||
			      value.getSExtValue() > exact_limit;
		if (out_of_range) {
			return fail("enumerator " + constant->getNameAsString() + " is beyond +-2^53");
		}

		record.enumerators.emplace_back(constant->getNameAsString(), value.getExtValue());
	}

	Type type;
	type.kind = Kind::Enum;
	type.cxx = cxx;
	type.display = cxx.substr(2);
	type.decl = static_cast<int>(out_.enums.size());
	out_.enums.push_back(std::move(record));
	return intern(std::move(type));
}

bool Lowering::is_struct_like(const CXXRecordDecl *rd, bool explicit_value) const {
	if (!rd->isAggregate() || rd->isPolymorphic() || rd->getNumBases() != 0 || rd->getNumVBases() != 0) {
		return false;
	}

	if (!explicit_value) {
		for (const CXXMethodDecl *method : rd->methods()) {
			if (!method->isImplicit() && !method->isStatic()) {
				return false;
			}
		}
	}

	return std::ranges::distance(rd->fields()) > 0;
}

std::expected<int, std::string> Lowering::register_struct(const CXXRecordDecl *rd, const std::string &cxx,
							  const std::vector<std::string> &parts, const Location &where,
							  RepresentationSource source) {
	StructDecl record;
	record.name = parts.back();
	record.scope.assign(parts.begin(), parts.end() - 1);
	record.cxx = cxx;
	record.where = where;
	record.representation_source = source;
	Suspended no_contracts(context_signature_);
	for (const FieldDecl *field : rd->fields()) {
		if (field->isBitField()) {
			return std::unexpected("field " + field->getNameAsString() + " is a bit-field");
		}

		auto type = lower_value(field->getType());
		if (!type) {
			return std::unexpected("field " + field->getNameAsString() + ": " + type.error());
		}

		record.fields.push_back({field->getNameAsString(), *type});
	}

	Type type;
	type.kind = Kind::Struct;
	type.cxx = cxx;
	type.display = cxx.substr(2);
	for (const auto &field : record.fields) {
		const auto &field_type = out_.types[static_cast<size_t>(field.type)];
		type.view |= field_type.view;
	}

	type.decl = static_cast<int>(out_.structs.size());
	out_.structs.push_back(std::move(record));
	return intern(std::move(type));
}

std::expected<int, std::string> Lowering::register_class(const CXXRecordDecl *rd, const std::string &cxx,
							 const std::vector<std::string> &parts, const Location &where,
							 RepresentationSource source) {
	sema_->ForceDeclarationOfImplicitMembers(const_cast<CXXRecordDecl *>(rd));
	const CXXDestructorDecl *dtor = rd->getDestructor();
	if (dtor == nullptr || dtor->isDeleted() || dtor->getAccess() != AS_public) {
		return std::unexpected("its destructor is not public");
	}

	ClassDecl record;
	record.name = parts.back();
	record.scope.assign(parts.begin(), parts.end() - 1);
	record.cxx = cxx;
	record.where = where;
	record.representation_source = source;
	for (const CXXConstructorDecl *ctor : rd->ctors()) {
		if (ctor->isCopyConstructor()) {
			record.copyable = !ctor->isDeleted() && ctor->getAccess() == AS_public;
		}
	}

	Type type;
	type.kind = Kind::Class;
	type.cxx = cxx;
	type.display = cxx.substr(2);
	type.decl = static_cast<int>(out_.classes.size());
	const int class_index = type.decl;
	out_.classes.push_back(std::move(record));
	pending_.emplace_back(rd, class_index);
	class_types_.push_back(intern(std::move(type)));
	return class_types_.back();
}

std::expected<int, std::string> Lowering::register_record(const CXXRecordDecl *record, bool classes_only) {
	if (!has_public_access(record)) {
		return std::unexpected("type is inaccessible outside its enclosing class");
	}

	const CXXRecordDecl *rd = record->getDefinition();
	auto parts = name_parts(record);
	if (!parts || record->getName().empty()) {
		return std::unexpected("an unnamed class cannot be named by consumers");
	}

	std::string cxx = "::" + join(*parts, "::");
	const auto *spec = dyn_cast<ClassTemplateSpecializationDecl>(record);
	if (spec != nullptr) {
		auto configured = specializations_.find(spec->getCanonicalDecl());
		if (configured == specializations_.end()) {
			return std::unexpected("template specialization is not configured");
		}

		cxx = configured->second.concrete;
		if (!cxx.starts_with("::")) {
			cxx.insert(0, "::");
		}

		parts->back() = configured->second.name;
	}

	if (auto it = type_ids_.find(cxx + '\x1f'); it != type_ids_.end()) {
		return it->second;
	}

	if (auto it = failed_.find(cxx); it != failed_.end()) {
		return std::unexpected(it->second);
	}

	auto fail = [&](std::string why) -> std::expected<int, std::string> {
		why = "class " + cxx.substr(2) + ": " + why;
		failed_[cxx] = why;
		return std::unexpected(why);
	};

	if (rd == nullptr) {
		return fail("it has no definition here");
	}

	const CXXRecordDecl *source_decl = spec != nullptr ? spec->getSpecializedTemplate()->getTemplatedDecl() : rd;
	const Location where = locate(source_decl);
	if (auto why = refuse(source_decl, where)) {
		return fail(*why);
	}

	const std::string name = cxx.substr(2);
	const bool configured_value = std::ranges::find(options_.value_types, name) != options_.value_types.end();
	const bool configured_identity =
	    std::ranges::find(options_.identity_types, name) != options_.identity_types.end();
	if (configured_value && configured_identity) {
		return fail("configured as both a value and an identity type");
	}

	auto annotation_error = [&](const std::string &why) {
		DiagnosticsEngine &diagnostics = context_->getDiagnostics();
		diagnostics.Report(rd->getLocation(), diagnostics.getCustomDiagID(DiagnosticsEngine::Error, "%0"))
		    << ("class " + name + ": " + why);
		return fail(why);
	};

	const std::string_view configured = configured_value ? "value" : configured_identity ? "identity" : "";
	auto directives = directives_for(rd, name, configured);
	if (!directives || ignored(*directives)) {
		return fail("excluded by xport directives");
	}

	const auto representation = directives->find({DirectiveKey::Representation, ""});
	for (const auto &[site, directive] : *directives) {
		if (site.first != DirectiveKey::Representation && site.first != DirectiveKey::Ignore &&
		    site.first != DirectiveKey::Rename) {
			return annotation_error(std::string(directive_name(site.first)) +
						" does not apply to a record");
		}
	}

	const bool annotated = representation != directives->end();
	const bool explicit_value = annotated && representation->second.value == "value";
	const bool explicit_identity = spec != nullptr || (annotated && representation->second.value == "identity");
	const auto source = annotated	      ? representation->second.by
			    : spec != nullptr ? RepresentationSource::Config
					      : RepresentationSource::Inferred;
	auto reject_representation = [&](const std::string &why) {
		return source != RepresentationSource::Inferred ? annotation_error(why) : fail(why);
	};

	if (rd->isUnion()) {
		return reject_representation("unions are not supported");
	}

	if (rd->getDescribedClassTemplate() != nullptr) {
		return reject_representation("template requires a configured instantiation");
	}

	if (spec == nullptr && !explicit_identity && is_struct_like(rd, explicit_value)) {
		if (classes_only && !explicit_value) {
			return std::unexpected("a struct");
		}

		auto id = register_struct(rd, cxx, *parts, where, source);
		if (id) {
			out_.structs[static_cast<size_t>(out_.types[static_cast<size_t>(*id)].decl)].exported_as =
			    exported_name(*directives);
			return id;
		}

		if (explicit_value) {
			return reject_representation(id.error());
		}
	}

	if (explicit_value) {
		return reject_representation("a value type needs a nonempty aggregate "
					     "with public value fields and no bases");
	}

	auto id = register_class(rd, cxx, *parts, where, source);
	if (!id) {
		return reject_representation(id.error());
	}

	out_.classes[static_cast<size_t>(out_.types[static_cast<size_t>(*id)].decl)].exported_as =
	    exported_name(*directives);
	return id;
}

void Lowering::note_enum(const clang::EnumDecl *decl) {
	const Location where = locate(decl);
	if (!has_public_access(decl) || refuse(decl, where)) {
		return;
	}

	auto id = register_enum(decl);
	if (!id && !id.error().ends_with("excluded by xport directives")) {
		skip(decl->getQualifiedNameAsString(), where, id.error());
	}
}

bool Lowering::is_adapted(const CXXRecordDecl *rd) {
	if (adapt_template_ == nullptr) {
		return false;
	}

	if (const auto *partial = dyn_cast<ClassTemplatePartialSpecializationDecl>(rd)) {
		rd = partial->getSpecializedTemplate()->getTemplatedDecl();
	}

	if (const auto *primary = rd->getDescribedClassTemplate()) {
		llvm::SmallVector<ClassTemplatePartialSpecializationDecl *> partials;
		adapt_template_->getPartialSpecializations(partials);
		return std::ranges::any_of(partials, [&](const ClassTemplatePartialSpecializationDecl *partial) {
			const TemplateArgument &argument = partial->getTemplateArgs()[0];
			const auto *record = argument.getAsType().getCanonicalType()->getAsCXXRecordDecl();
			const auto *name = argument.getAsType()->getAs<TemplateSpecializationType>();
			const TemplateDecl *adapted =
			    name != nullptr ? name->getTemplateName().getAsTemplateDecl() : nullptr;
			return record == nullptr && adapted != nullptr &&
			       adapted->getCanonicalDecl() == primary->getCanonicalDecl();
		});
	}

	if (rd->isDependentContext()) {
		return false;
	}

	const auto adapter = adapter_for(context_->getCanonicalTagType(rd));
	// An adapter with errors is reported where the type is used.
	return adapter && *adapter != nullptr;
}

void Lowering::note_class(const CXXRecordDecl *rd) {
	if (!has_public_access(rd)) {
		return;
	}

	if (const auto *primary = rd->getDescribedClassTemplate();
	    primary != nullptr && std::ranges::any_of(specializations_, [&](const auto &entry) {
		    const auto *spec = cast<ClassTemplateSpecializationDecl>(entry.first);
		    return spec->getSpecializedTemplate()->getCanonicalDecl() == primary->getCanonicalDecl();
	    })) {
		return;
	}

	// An adapted type is converted whole, so neither it nor what is declared inside it is bound.
	for (const DeclContext *dc = rd; const auto *enclosing = dyn_cast<CXXRecordDecl>(dc); dc = dc->getParent()) {
		if (is_adapted(enclosing)) {
			return;
		}
	}

	auto id = register_record(rd, true);
	if (!id && id.error() != "a struct") {
		const Location where = locate(rd);
		const bool quiet = id.error().find("outside the include roots") != std::string::npos ||
				   id.error().find("excluded namespace") != std::string::npos ||
				   id.error().find("system header") != std::string::npos ||
				   id.error().find("unnamed") != std::string::npos ||
				   id.error().ends_with("excluded by xport directives");
		skip(rd->getNameAsString(), where, id.error(), quiet);
	}
}

} // namespace xport::ast
