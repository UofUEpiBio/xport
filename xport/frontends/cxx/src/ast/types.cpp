#include "lowering.hpp"

#include <clang/AST/QualTypeNames.h>
#include <clang/Sema/Lookup.h>

#include "declarations.hpp"

#include <algorithm>

namespace xport::ast {

namespace {

// What the generated shim calls on an adapter of each shape. Signatures are left to the shim's compiler.
struct ShapeMembers {
	std::string_view shape;
	std::array<std::string_view, 4> required;
};

constexpr ShapeMembers shape_members[] = {
    {"text", {"read", "build"}},
    {"text_view", {"read", "build"}},
    {"sequence", {"size", "read", "build"}},
    {"view", {"data", "size", "over"}},
    {"set", {"size", "read", "build"}},
    {"map", {"size", "read", "build"}},
    {"optional", {"has", "get", "none", "some"}},
    {"pair", {"get", "build"}},
    {"tuple", {"get", "build"}},
    {"variant", {"index", "get", "build"}},
    {"unique", {"release", "adopt"}},
    {"shared", {"get"}},
    {"weak", {"lock", "watch"}},
    {"function", {"empty", "build"}},
    {"function_view", {"over"}},
};

} // namespace

bool Lowering::has_member(const ClassTemplateSpecializationDecl *adapter, std::string_view name) const {
	clang::LookupResult found(*sema_, &context_->Idents.get(name), adapter->getLocation(),
				  clang::Sema::LookupOrdinaryName);
	found.suppressDiagnostics();
	// Looks through base classes too.
	sema_->LookupQualifiedName(found, const_cast<ClassTemplateSpecializationDecl *>(adapter));
	return !found.empty();
}

std::expected<void, std::string> Lowering::check_members(const ClassTemplateSpecializationDecl *adapter,
							 std::string_view shape, const std::string &written) const {
	const auto missing = [&](std::string_view name) {
		return std::unexpected("'" + written + "': its adapter has shape " + std::string(shape) + " but no `" +
				       std::string(name) + "`");
	};

	const auto *entry = std::ranges::find(shape_members, shape, &ShapeMembers::shape);
	if (entry == std::end(shape_members)) {
		return std::unexpected("'" + written + "': `shape` must be one of xport::shapes");
	}

	for (std::string_view name : entry->required) {
		if (!name.empty() && !has_member(adapter, name)) {
			return missing(name);
		}
	}

	// Data is read in bulk only if it can also be copied in bulk.
	if (shape == "sequence" && has_member(adapter, "data") && !has_member(adapter, "copy")) {
		return missing("copy");
	}

	return {};
}

std::expected<int, std::string> Lowering::unit() {
	Type type;
	type.kind = Kind::Unit;
	type.cxx = "void";
	type.display = "void";
	return intern(std::move(type));
}

bool Lowering::is_char(QualType t) {
	const auto *builtin = t.getCanonicalType()->getAs<BuiltinType>();
	return builtin != nullptr &&
	       (builtin->getKind() == BuiltinType::Char_S || builtin->getKind() == BuiltinType::Char_U);
}

std::vector<QualType> Lowering::template_types(const ClassTemplateSpecializationDecl *spec) {
	std::vector<QualType> out;
	for (const TemplateArgument &arg : spec->getTemplateArgs().asArray()) {
		if (arg.getKind() == TemplateArgument::Type) {
			out.push_back(arg.getAsType());
		} else if (arg.getKind() == TemplateArgument::Pack) {
			for (const TemplateArgument &inner : arg.pack_elements()) {
				if (inner.getKind() == TemplateArgument::Type) {
					out.push_back(inner.getAsType());
				}
			}
		}
	}

	return out;
}

std::expected<int, std::string> Lowering::lower_collection_element(QualType element) {
	PathStep step(context_signature_, "elem");
	return element->isPointerType() ? lower_pointer(element) : lower_value(element);
}

std::string Lowering::where_now() const {
	const auto &c = context_signature_;
	std::string out = (c.parameter == "return" ? "result" : "parameter '" + c.parameter + "'");
	for (const std::string &segment : c.path) {
		out += (&segment == &c.path.front() ? ", " : ".") + segment;
	}

	return out;
}

PointerSite Lowering::site_here(const std::string &path) const {
	const auto &c = context_signature_;
	PointerSite site;
	site.declaration = c.declaration;
	site.instance = c.instance;
	site.parameter = c.parameter;
	site.path = path;
	site.where = where_now();
	site.scope = c.scope;
	site.parameters = c.parameters;
	site.function = c.function;
	site.input = c.input;
	site.has_object = c.has_object || std::ranges::contains(c.path, "result");
	site.nested = !c.path.empty();
	site.top_level_parameter = c.path.empty() && c.self_index >= 0;
	site.self_index = c.self_index;
	if (c.self_index >= 0) {
		const auto i = static_cast<size_t>(c.self_index);
		site.next_is_integer = i < c.next_is_integer.size() && c.next_is_integer[i];
		const bool inside_callable = std::ranges::any_of(
		    c.path, [](const std::string &s) { return s == "result" || s.starts_with("arg"); });
		if (i < c.evidence.size() && !inside_callable) {
			site.evidence = c.evidence[i];
		}
	}

	return site;
}

std::expected<int, std::string> Lowering::lower_pointer(QualType pointer) {
	const auto &c = context_signature_;
	const QualType pointee = pointer->getPointeeType();
	const std::string written = pointer.getAsString(policy());
	if (!c.active) {
		return std::unexpected("'" + written + "': a pointer needs a function signature to carry its contract");
	}

	if (pointee.isVolatileQualified() || pointee->isFunctionType()) {
		return std::unexpected("'" + written + "': unsupported pointee");
	}

	auto id = lower_value(pointee.getUnqualifiedType());
	if (!id) {
		return std::unexpected(id.error());
	}

	const Type &item = out_.types[static_cast<size_t>(*id)];
	const bool collection = item.kind == Kind::Array || item.kind == Kind::Accessor;
	if ((collection && (contains_view(*id) || contains_pointer(*id) || item.shape == "view")) ||
	    (!collection && item.kind != Kind::Scalar && item.kind != Kind::String && item.kind != Kind::Enum)) {
		return std::unexpected("'" + written +
				       "': the pointee must be a scalar, enum, string or "
				       "self-contained collection");
	}

	if (is_char(pointee.getUnqualifiedType()) && pointee.isConstQualified()) {
		return std::unexpected("'" + written +
				       "': C strings are not supported (use std::string "
				       "or std::string_view)");
	}

	const std::string path = join(c.path, ".");
	PointerFacts stated;
	if (auto it = c.inline_facts.find(c.parameter + "#" + path); it != c.inline_facts.end()) {
		stated = it->second;
	}

	PointerSite site = site_here(path);
	site.pointee = collection		   ? PointeeClass::Collection
		       : item.kind == Kind::String ? PointeeClass::String
		       : item.kind == Kind::Enum   ? PointeeClass::Enum
						   : PointeeClass::Scalar;
	site.pointee_const = pointee.isConstQualified();
	PointerFacts directives;
	auto source = RepresentationSource::Inferred;
	if (path.empty() && c.directives != nullptr) {
		const std::string target = c.parameter == "return" ? "" : c.parameter;
		for (auto key : {DirectiveKey::Nullable, DirectiveKey::Mutability}) {
			if (auto at = c.directives->find({key, target}); at != c.directives->end()) {
				const auto &d = at->second;
				source = std::max(source, d.by);
				if (key == DirectiveKey::Nullable) {
					directives.nullable = d.value == "true";
				} else {
					directives.writable = d.value == "writable";
				}
			}
		}
	}

	auto indirection = pointer_contracts_.resolve_pointer(site, stated, directives, source);
	if (!indirection && !directives.empty() && !indirection.error().contains("missing pointer fact")) {
		return std::unexpected("xport directive: " + indirection.error());
	}

	if (!indirection) {
		return std::unexpected(indirection.error());
	}

	if (collection && indirection->extent != ExtentKind::One) {
		return std::unexpected(where_now() + ": pointers to collections require extent:one");
	}

	indirection->has_receiver =
	    indirection->extent == ExtentKind::FromParam && site.function == FunctionClass::Method;
	Type type;
	type.kind = Kind::Pointer;
	type.indirection = std::move(*indirection);
	type.args.push_back(*id);
	type.mutable_pointees = type.indirection.writable;
	type.retained_pointees = type.indirection.lifetime != Lifetime::Call;
	type.contract_key = type.indirection.key();
	type.cxx = std::string(site.pointee_const ? "const " : "") + item.cxx + " *";
	type.display = written;
	return intern(std::move(type));
}

std::expected<int, std::string> Lowering::lower_value_inner(QualType t, HandleVector handle_vector) {
	const QualType canonical = t.getCanonicalType().getUnqualifiedType();
	const std::string written = t.getAsString(policy());
	if (canonical->isReferenceType() || canonical->isPointerType()) {
		return std::unexpected("'" + written + "': a reference or pointer is not a value here");
	}

	if (const auto *enum_decl = dyn_cast_or_null<clang::EnumDecl>(canonical->getAsTagDecl())) {
		return register_enum(enum_decl);
	}

	if (const CXXRecordDecl *rd = canonical->getAsCXXRecordDecl()) {
		const auto adapter = adapter_for(canonical);
		if (!adapter) {
			return std::unexpected(adapter.error());
		}

		if (*adapter != nullptr) {
			return lower_adapted(canonical, written, *adapter, handle_vector);
		}

		if (const auto *spec = dyn_cast<ClassTemplateSpecializationDecl>(rd);
		    spec != nullptr && sm().isInSystemHeader(rd->getLocation())) {
			const std::string name = std_name(spec->getSpecializedTemplate());
			return std::unexpected("'" + written + "': the standard type " + name +
					       " is not supported (no xport::adapt applies to it; a container with a "
					       "comparator, hasher or allocator that has state has none)");
		}

		if (sm().isInSystemHeader(rd->getLocation())) {
			return std::unexpected("'" + written + "' is a standard library type that is not supported");
		}

		auto id = register_record(rd);
		if (!id) {
			return std::unexpected(id.error());
		}

		return *id;
	}

	auto scalar = lower_scalar(t, *context_);
	if (!scalar) {
		return std::unexpected(scalar.error());
	}

	Type type;
	type.kind = Kind::Scalar;
	type.dtype = scalar->dtype;
	type.cxx = scalar->cxx;
	type.display = written;
	return intern(std::move(type));
}

bool Lowering::holds_class(int type) const {
	const Type &t = out_.types[static_cast<size_t>(type)];
	return t.kind == Kind::Class || std::ranges::any_of(t.args, [&](int a) { return holds_class(a); });
}

std::expected<const ClassTemplateSpecializationDecl *, std::string> Lowering::adapter_for(QualType type) {
	if (adapt_template_ == nullptr) {
		return nullptr;
	}

	const SourceLocation at = adapt_template_->getLocation();
	const unsigned errors = sema_->getDiagnostics().getClient()->getNumErrors();
	TemplateArgumentListInfo arguments(at, at);
	arguments.addArgument(
	    TemplateArgumentLoc(TemplateArgument(type), context_->getTrivialTypeSourceInfo(type, at)));
	const QualType adapt = sema_->CheckTemplateIdType(ElaboratedTypeKeyword::None, TemplateName(adapt_template_),
							  at, arguments, nullptr, false);
	const bool complete = !adapt.isNull() && sema_->isCompleteType(at, adapt);
	// A broken specialization can still look complete.
	if (sema_->getDiagnostics().getClient()->getNumErrors() != errors) {
		return std::unexpected("'" + type.getAsString(policy()) + "': its xport::adapt has errors");
	}

	if (!complete) {
		return nullptr;
	}

	return cast<ClassTemplateSpecializationDecl>(adapt->getAsCXXRecordDecl());
}

// Spelled from the lowered parts, so that fixed-width names such as int64_t stay portable, and without
// defaulted arguments. A type of the library's own is spelled as Clang names it.
std::expected<std::string, std::string> Lowering::spelling(QualType type, const std::vector<Part> &parts) const {
	const auto *spec = dyn_cast<ClassTemplateSpecializationDecl>(type->getAsCXXRecordDecl());
	if (spec == nullptr || !sm().isInSystemHeader(spec->getLocation())) {
		return TypeName::getFullyQualifiedName(type, *context_, policy(), true);
	}

	const auto arguments = spec->getTemplateArgs().asArray();
	const TemplateParameterList *parameters = spec->getSpecializedTemplate()->getTemplateParameters();
	size_t count = arguments.size();
	while (count > 0 && arguments[count - 1].getKind() != TemplateArgument::Pack &&
	       clang::isSubstitutedDefaultArgument(*context_, arguments[count - 1],
						   parameters->getParam(static_cast<unsigned>(count - 1)), arguments,
						   0)) {
		--count;
	}

	std::vector<std::string> spelled;
	const auto spell = [&](const auto &self, const TemplateArgument &argument) -> bool {
		if (argument.getKind() == TemplateArgument::Pack) {
			return std::ranges::all_of(argument.pack_elements(),
						   [&](const TemplateArgument &inner) { return self(self, inner); });
		}

		if (argument.getKind() == TemplateArgument::Integral) {
			// All ones is a span's dynamic extent, which is its default.
			if (!argument.getAsIntegral().isAllOnes()) {
				spelled.push_back(std::to_string(argument.getAsIntegral().getZExtValue()));
			}

			return true;
		}

		if (argument.getKind() != TemplateArgument::Type) {
			return false;
		}

		const QualType given = argument.getAsType();
		for (const Part &part : parts) {
			if (context_->hasSameUnqualifiedType(part.type, given)) {
				spelled.push_back((given.isConstQualified() ? "const " : "") + part.cxx);
				return true;
			}
		}

		const auto *record = given->getAsCXXRecordDecl();
		if (record != nullptr && !sm().isInSystemHeader(record->getLocation()) &&
		    (!has_public_access(record) || !name_parts(record))) {
			return false;
		}

		spelled.push_back(TypeName::getFullyQualifiedName(given, *context_, policy(), false));
		return true;
	};

	for (size_t i = 0; i < count; i++) {
		if (!spell(spell, arguments[i])) {
			return std::unexpected("'" + type.getAsString(policy()) +
					       "': a template argument cannot be named from outside");
		}
	}

	return std_name(spec->getSpecializedTemplate()) + "<" + join(spelled, ", ") + ">";
}

std::expected<int, std::string> Lowering::lower_adapted(QualType type, const std::string &written,
							const ClassTemplateSpecializationDecl *adapter,
							HandleVector handle_vector) {
	const auto alias = [&](llvm::StringRef name) -> const TypedefNameDecl * {
		for (const Decl *member : adapter->decls()) {
			if (const auto *found = dyn_cast<TypedefNameDecl>(member); found && found->getName() == name) {
				return found;
			}
		}

		return nullptr;
	};

	const TypedefNameDecl *declared = alias("shape");
	if (declared == nullptr) {
		return std::unexpected("'" + written + "': its xport::adapt declares no `shape`");
	}

	const CXXRecordDecl *shape = declared->getUnderlyingType().getCanonicalType()->getAsCXXRecordDecl();
	if (shape == nullptr || !llvm::StringRef(shape->getQualifiedNameAsString()).starts_with("xport::shapes::")) {
		return std::unexpected("'" + written + "': `shape` must be one of xport::shapes");
	}

	std::vector<QualType> parts;
	std::optional<llvm::APSInt> extent;
	if (const auto *spec = dyn_cast<ClassTemplateSpecializationDecl>(shape)) {
		parts = template_types(spec);
		const auto arguments = spec->getTemplateArgs().asArray();
		if (arguments.size() == 2 && arguments[1].getKind() == TemplateArgument::Integral &&
		    !arguments[1].getAsIntegral().isAllOnes()) {
			extent = arguments[1].getAsIntegral();
		}
	}

	// GDecl integers are signed OCaml ints.
	if (extent && extent->getActiveBits() > 62) {
		return std::unexpected("'" + written + "': extent exceeds the GAD integer range");
	}

	if (auto checked = check_members(adapter, shape->getName(), written); !checked) {
		return std::unexpected(checked.error());
	}

	if (!adapting_.insert(type.getTypePtr()).second) {
		return std::unexpected("'" + written + "': its adapter refers back to itself");
	}

	Type made;
	made.shape = shape->getNameAsString();
	made.display = written;
	if (extent) {
		made.extent = extent->getZExtValue();
	}

	const auto *spec = dyn_cast<ClassTemplateSpecializationDecl>(type->getAsCXXRecordDecl());
	made.container = spec != nullptr ? spec->getSpecializedTemplate()->getNameAsString()
					 : type->getAsCXXRecordDecl()->getNameAsString();

	if (made.shape == "unique" || made.shape == "shared" || made.shape == "weak") {
		adapting_.erase(type.getTypePtr());
		return std::unexpected("'" + written + "': a smart pointer must be a direct parameter or result");
	}

	if (made.shape == "function" || made.shape == "function_view") {
		adapting_.erase(type.getTypePtr());
		add_adapter_file(adapter);
		auto id = lower_callback(parts.front()->getAs<FunctionProtoType>(), written, type);
		if (!id || made.shape == "function") {
			return id;
		}

		Type view = out_.types[static_cast<size_t>(*id)];
		view.shape = made.shape;
		view.contract_key += made.shape; // converted differently from a callable that owns
		return intern(std::move(view));
	}

	std::vector<Part> spelled;
	std::expected<void, std::string> lowered;
	if (made.shape == "text" || made.shape == "text_view") {
		made.kind = Kind::String;
		made.view = made.shape == "text_view";
	} else if (made.shape == "optional" || made.shape == "pair" || made.shape == "tuple" ||
		   made.shape == "variant") {
		lowered = lower_parts(made, parts, written, spelled);
	} else {
		lowered = lower_items(made, parts, has_member(adapter, "data"), written, handle_vector, spelled);
	}

	adapting_.erase(type.getTypePtr());
	if (!lowered) {
		const bool library = spec == nullptr || !sm().isInSystemHeader(spec->getLocation());
		return std::unexpected(library ? "'" + written + "', adapted: " + lowered.error() : lowered.error());
	}

	if (const TypedefNameDecl *name = alias("spelling")) {
		made.cxx = TypeName::getFullyQualifiedName(name->getUnderlyingType(), *context_, policy(), false);
		made.display = made.cxx;
	} else {
		auto cxx = spelling(type, spelled);
		if (!cxx) {
			return std::unexpected(cxx.error());
		}

		made.cxx = *cxx;
	}

	add_adapter_file(adapter);
	return intern(std::move(made));
}

std::expected<void, std::string> Lowering::lower_parts(Type &made, const std::vector<QualType> &parts,
						       const std::string &written, std::vector<Part> &spelled) {
	const bool fields = made.shape == "pair" || made.shape == "tuple";
	for (const QualType &part : parts) {
		if (part.isConstQualified() || part.isVolatileQualified()) {
			return std::unexpected("'" + written + "': a const element type is not supported");
		}

		auto id = lower_value(part);
		if (!id && fields && part->isRecordType()) {
			auto candidate = lower_value_inner(part);
			if (candidate) {
				Type item = out_.types[static_cast<size_t>(*candidate)];
				if (item.kind == Kind::Class && out_.classes[static_cast<size_t>(item.decl)].copyable) {
					item.value_handle = true;
					item.contract_key = "value-handle";
					id = intern(std::move(item));
				}
			}
		}

		if (!id) {
			return std::unexpected(id.error());
		}

		made.args.push_back(*id);
		made.view |= out_.types[static_cast<size_t>(*id)].view;
		spelled.push_back({part, out_.types[static_cast<size_t>(*id)].cxx});
	}

	made.kind = made.shape == "optional" ? Kind::Optional : made.shape == "variant" ? Kind::Variant : Kind::Tuple;
	made.pair = made.shape == "pair";
	return {};
}

std::expected<void, std::string> Lowering::lower_items(Type &made, const std::vector<QualType> &parts, bool data,
						       const std::string &written, HandleVector handle_vector,
						       std::vector<Part> &spelled) {
	const bool view = made.shape == "view", map = made.shape == "map";
	const QualType first = parts.front();
	if (!map && (first.isVolatileQualified() || (!view && first.isConstQualified()))) {
		return std::unexpected("'" + written + "': unsupported element qualifiers");
	}

	// A map's entries are pairs of its keys and values, whatever the map's own entry type is.
	std::expected<int, std::string> element;
	if (map) {
		Type entry;
		entry.shape = "pair";
		entry.display = written;
		if (auto lowered = lower_parts(entry, parts, written, spelled); !lowered) {
			return lowered;
		}

		entry.cxx = "std::pair<" + spelled[0].cxx + ", " + spelled[1].cxx + ">";
		entry.container = "pair";
		element = intern(std::move(entry));
	} else if (made.shape == "sequence" && data && !made.extent && handle_vector != HandleVector::Unsupported) {
		element = lower_handle_element(made, first.getUnqualifiedType(), handle_vector);
	} else {
		element = lower_collection_element(first.getUnqualifiedType());
	}

	if (!element) {
		return std::unexpected(element.error());
	}

	const Type &item = out_.types[static_cast<size_t>(*element)];
	if (view && (item.kind != Kind::Scalar || item.dtype == Dtype::Bool)) {
		return std::unexpected("'" + written + "': span requires a non-boolean scalar element");
	}

	// Items in order cross as an array; handles, and items with no order to index by, through an accessor.
	const bool ordered = view || made.shape == "sequence";
	made.kind = ordered && item.kind != Kind::Class ? Kind::Array : Kind::Accessor;
	made.contiguous = made.shape == "sequence" && data && item.kind == Kind::Scalar && item.dtype != Dtype::Bool;
	made.const_element = view && first.isConstQualified();
	made.args = {*element};
	made.view = item.view;
	made.mutable_pointees = item.mutable_pointees;
	made.retained_pointees = item.retained_pointees;
	made.contract_key += item.contract_key;
	if (!map) {
		spelled.push_back({first, item.cxx});
	}

	return {};
}

// The element of a sequence that may hold handles to the library's objects.
std::expected<int, std::string> Lowering::lower_handle_element(Type &sequence, QualType item_type,
							       HandleVector handle_vector) {
	const auto smart = smart_pointer(item_type);
	if (handle_vector == HandleVector::Borrowed && !smart) {
		const QualType object = item_type->isPointerType() ? item_type->getPointeeType() : item_type;
		if (object->isRecordType() && !object.hasQualifiers()) {
			auto id = lower_value_inner(object);
			if (id && out_.types[static_cast<size_t>(*id)].kind == Kind::Class) {
				sequence.borrowed_vector = true;
				sequence.contract_key = "borrowed-vector";
				if (!item_type->isPointerType()) {
					return id;
				}

				Type pointer = out_.types[static_cast<size_t>(*id)];
				pointer.cxx += " *";
				pointer.contract_key = "borrowed-vector-element";
				return intern(std::move(pointer));
			}
		}
	}

	if (!smart || smart->form != Form::SharedPtr || smart->pointee.hasQualifiers()) {
		if (handle_vector == HandleVector::Borrowed) {
			return std::unexpected("a receiver-owned vector requires class elements");
		}

		if (handle_vector == HandleVector::Snapshot && item_type->isRecordType()) {
			auto value = lower_value_inner(item_type);
			if (value) {
				const auto &item = out_.types[static_cast<size_t>(*value)];
				if (item.kind == Kind::Class && out_.classes[static_cast<size_t>(item.decl)].copyable) {
					return value;
				}
			}
		}

		return lower_collection_element(item_type);
	}

	auto pointee = lower_value_inner(smart->pointee);
	if (!pointee) {
		return std::unexpected(pointee.error());
	}

	Type shared = out_.types[static_cast<size_t>(*pointee)];
	if (shared.kind != Kind::Class) {
		return std::unexpected("a shared pointer collection must contain class handles");
	}

	if (handle_vector == HandleVector::Borrowed) {
		sequence.borrowed_vector = true;
		sequence.contract_key = "borrowed-vector";
	}

	shared.container = "shared_ptr";
	shared.contract_key = "shared-vector-element";
	auto holder = holder_of(*smart, shared.cxx);
	if (!holder) {
		return std::unexpected(holder.error());
	}

	shared.cxx = *holder;
	return intern(std::move(shared));
}

std::expected<int, std::string> Lowering::lower_value(QualType t) {
	auto id = lower_value_inner(t);
	if (id && out_.types[static_cast<size_t>(*id)].kind == Kind::Callback) {
		return std::unexpected("a callback must be a direct parameter or result");
	}

	if (id && out_.types[static_cast<size_t>(*id)].shape == "view") {
		return std::unexpected("'" + t.getAsString(policy()) +
				       "': a span must be a direct parameter or result");
	}

	if (id && out_.types[static_cast<size_t>(*id)].kind == Kind::Class) {
		return std::unexpected("'" + t.getAsString(policy()) +
				       "' is a class, which is a handle and cannot sit "
				       "inside a struct, optional, variant or tuple");
	}

	return id;
}

void Lowering::add_adapter_file(const ClassTemplateSpecializationDecl *adapter) {
	// The adapters xport ships come with xport.h.
	if (const std::string file = locate(adapter).file; file != locate(adapt_template_).file) {
		out_.adapter_files.insert(file);
	}
}

std::optional<Lowering::SmartPointer> Lowering::smart_pointer(QualType t) {
	const QualType type = t.getCanonicalType().getUnqualifiedType();
	if (type->getAsCXXRecordDecl() == nullptr) {
		return std::nullopt;
	}

	// An adapter with errors is reported by whatever lowers the type next.
	const auto adapter = adapter_for(type);
	if (!adapter || *adapter == nullptr) {
		return std::nullopt;
	}

	for (const Decl *member : (*adapter)->decls()) {
		const auto *alias = dyn_cast<TypedefNameDecl>(member);
		if (alias == nullptr || alias->getName() != "shape") {
			continue;
		}

		const auto *shape = dyn_cast_or_null<ClassTemplateSpecializationDecl>(
		    alias->getUnderlyingType().getCanonicalType()->getAsCXXRecordDecl());
		if (shape == nullptr ||
		    !llvm::StringRef(shape->getQualifiedNameAsString()).starts_with("xport::shapes::")) {
			break;
		}

		const llvm::StringRef name = shape->getName();
		if (name != "unique" && name != "shared" && name != "weak") {
			break;
		}

		const Form form = name == "unique"   ? Form::UniquePtr
				  : name == "shared" ? Form::SharedPtr
						     : Form::WeakPtr;
		return SmartPointer{form, template_types(shape).front(), type, *adapter};
	}

	return std::nullopt;
}

std::expected<std::string, std::string> Lowering::holder_of(const SmartPointer &pointer, const std::string &pointee) {
	const char *shape = pointer.form == Form::UniquePtr   ? "unique"
			    : pointer.form == Form::SharedPtr ? "shared"
							      : "weak";
	if (auto checked = check_members(pointer.adapter, shape, pointer.type.getAsString(policy())); !checked) {
		return std::unexpected(checked.error());
	}

	add_adapter_file(pointer.adapter);
	return spelling(pointer.type, {{pointer.pointee, pointee}});
}

std::expected<TypeUse, std::string> Lowering::lower_use(QualType t, bool result) {
	TypeUse use;
	use.display = t.getAsString(policy());
	QualType base = t;
	Form form = Form::Value;
	if (t->isRValueReferenceType()) {
		return std::unexpected("'" + use.display + "': rvalue references are not supported");
	}

	if (t->isLValueReferenceType()) {
		base = t->getPointeeType();
		form = base.isConstQualified() ? Form::ConstLRef : Form::LRef;
	} else if (t->isPointerType()) {
		base = t->getPointeeType();
		if (base->isFunctionType()) {
			return std::unexpected("'" + use.display +
					       "': raw function pointers do not carry callback userdata");
		}

		form = base.isConstQualified() ? Form::ConstPointer : Form::Pointer;
	}

	base = base.getUnqualifiedType();
	if (form == Form::ConstPointer && is_char(base)) {
		return std::unexpected("'" + use.display +
				       "': C strings are not supported (use std::string "
				       "or std::string_view)");
	}

	if (auto smart = smart_pointer(base)) {
		if (smart->pointee.isVolatileQualified()) {
			return std::unexpected("'" + use.display +
					       "': volatile smart-pointer pointees are unsupported");
		}

		const bool by_value = form == Form::Value;
		const bool copyable = smart->form != Form::UniquePtr;
		// Copy the control block from a returned reference. For input, a
		// non-const reference could reassign the caller's smart pointer.
		bool input_copy = false;
		if (!result && form == Form::LRef && context_signature_.directives != nullptr) {
			const auto &directives = *context_signature_.directives;
			const auto direction = directives.find({DirectiveKey::Dir, context_signature_.parameter});
			input_copy = direction != directives.end() && direction->second.value == "in";
		}

		const bool copy_reference =
		    copyable && (form == Form::ConstLRef || (form == Form::LRef && (result || input_copy)));
		const bool shared_inout = !result && form == Form::LRef && smart->form == Form::SharedPtr &&
					  !smart->pointee.hasQualifiers() && !input_copy;
		if (!by_value && !copy_reference && !shared_inout) {
			return std::unexpected("'" + use.display +
					       (copyable && form == Form::LRef
						    ? "': a mutable smart-pointer reference needs dir=in to "
						      "pass "
						      "a copy without write-back"
						    : "': this smart-pointer form must be passed by value"));
		}

		auto pointee = lower_value_inner(smart->pointee.getUnqualifiedType());
		if (!pointee) {
			return std::unexpected(pointee.error());
		}

		const Type &item = out_.types[static_cast<size_t>(*pointee)];
		if (smart->form == Form::SharedPtr && smart->pointee.isConstQualified() &&
		    (item.kind == Kind::Array || item.kind == Kind::Accessor) && !contains_view(*pointee) &&
		    !contains_pointer(*pointee) && item.shape != "view") {
			Type optional;
			optional.kind = Kind::Optional;
			optional.container = "shared_const_collection";
			auto holder = holder_of(*smart, item.cxx);
			if (!holder) {
				return std::unexpected(holder.error());
			}

			optional.cxx = *holder;
			optional.display = use.display;
			optional.args.push_back(*pointee);
			use.type = intern(std::move(optional));
			use.form = result ? Form::Value : form;
			return use;
		}

		if (smart->pointee.isConstQualified() || item.kind != Kind::Class) {
			return std::unexpected("'" + use.display +
					       "': a smart pointer must own a mutable class or "
					       "share a const collection");
		}

		auto holder = holder_of(*smart, item.cxx);
		if (!holder) {
			return std::unexpected(holder.error());
		}

		if (shared_inout) {
			use.type = shared_handle_value(*pointee, *holder);
			use.form = Form::LRef;
		} else {
			use.type = *pointee;
			use.form = smart->form;
			use.holder = *holder;
		}

		return use;
	}

	const auto *directives = context_signature_.directives;
	const auto borrow = [&] {
		if (!result || context_signature_.function != FunctionClass::Method || directives == nullptr ||
		    (form != Form::LRef && form != Form::ConstLRef && form != Form::Value)) {
			return false;
		}

		const auto parent = directives->find({DirectiveKey::Parent, ""});
		return parent != directives->end() && parent->second.value == "self";
	}();

	const HandleVector handle_vector =
	    borrow										? HandleVector::Borrowed
	    : form == Form::Value || form == Form::ConstLRef || (!result && form == Form::LRef) ? HandleVector::Snapshot
	    : (result && form == Form::LRef) ? HandleVector::SharedOnly
					     : HandleVector::Unsupported;
	auto id = lower_value_inner(base, handle_vector);
	if (!id) {
		return std::unexpected(id.error());
	}

	if (out_.types[static_cast<size_t>(*id)].shape == "view" && form != Form::Value && form != Form::ConstLRef) {
		return std::unexpected("'" + use.display + "': pass a span by value or const reference");
	}

	if (result && out_.types[static_cast<size_t>(*id)].shape == "function_view") {
		return std::unexpected("'" + use.display + "': a callable that owns nothing can only be a parameter");
	}

	if (out_.types[static_cast<size_t>(*id)].kind == Kind::Callback && form != Form::Value &&
	    form != Form::ConstLRef) {
		return std::unexpected("pass a callback by value or const reference");
	}

	const bool is_class = out_.types[static_cast<size_t>(*id)].kind == Kind::Class;
	if (!is_class && (form == Form::Pointer || form == Form::ConstPointer)) {
		// The pointer is part of the type, with its own contract, so it can sit
		// in a collection or a callable too.
		id = lower_pointer(t);
		if (!id) {
			return std::unexpected(id.error());
		}

		form = Form::Value;
	}

	if (borrow && form == Form::Value) {
		const auto &type = out_.types[static_cast<size_t>(*id)];
		if (type.borrowed_vector && out_.types[static_cast<size_t>(type.args[0])].container != "shared_ptr") {
			return std::unexpected("a borrowed vector returned by value needs "
					       "shared-pointer elements");
		}
	}

	use.type = *id;
	use.form = form;
	return use;
}

std::expected<TypeUse, std::string> Lowering::lower_result(QualType t) {
	if (t->isVoidType()) {
		TypeUse use;
		use.display = "void";
		use.type = *unit();
		return use;
	}

	return lower_use(t, true);
}

} // namespace xport::ast
