#include "lowering.hpp"

#include "declarations.hpp"

#include <algorithm>

namespace xport::ast {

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

std::expected<int, std::string>
Lowering::lower_composite(const std::string &name, const std::vector<QualType> &elements, const std::string &display) {
	Type type;
	type.display = display;
	std::vector<std::string> spellings;
	for (const QualType &element : elements) {
		if (element.isConstQualified() || element.isVolatileQualified()) {
			return std::unexpected("'" + display + "': a const element type is not supported");
		}

		auto id = lower_value(element);
		if (!id && (name == "pair" || name == "tuple") && element->isRecordType()) {
			auto candidate = lower_value_inner(element);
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

		type.args.push_back(*id);
		type.view |= out_.types[static_cast<size_t>(*id)].view;
		spellings.push_back(out_.types[static_cast<size_t>(*id)].cxx);
	}

	if (name == "optional") {
		type.kind = Kind::Optional;
	} else if (name == "variant") {
		type.kind = Kind::Variant;
	} else {
		type.kind = Kind::Tuple;
		type.pair = name == "pair";
	}

	type.cxx = "std::" + name + "<" + join(spellings, ", ") + ">";
	return intern(std::move(type));
}

bool Lowering::has_policy(QualType actual, const char *name, QualType element, QualType mapped) const {
	const auto *policy =
	    dyn_cast_or_null<ClassTemplateSpecializationDecl>(actual.getCanonicalType()->getAsCXXRecordDecl());
	if (policy == nullptr || std_name(policy->getSpecializedTemplate()) != name) {
		return false;
	}

	const auto arguments = template_types(policy);
	if (arguments.size() != 1) {
		return false;
	}

	if (mapped.isNull()) {
		return context_->hasSameType(arguments[0], element);
	}

	const auto *pair =
	    dyn_cast_or_null<ClassTemplateSpecializationDecl>(arguments[0].getCanonicalType()->getAsCXXRecordDecl());
	if (pair == nullptr || std_name(pair->getSpecializedTemplate()) != "std::pair") {
		return false;
	}

	const auto fields = template_types(pair);
	return fields.size() == 2 && context_->hasSameType(fields[0], element.withConst()) &&
	       context_->hasSameType(fields[1], mapped);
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
	if ((collection && (contains_view(*id) || contains_pointer(*id) || item.container == "span")) ||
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

std::expected<int, std::string> Lowering::lower_collection(const std::string &container,
							   const ClassTemplateSpecializationDecl *spec,
							   const std::vector<QualType> &elements,
							   const std::string &display, HandleVector handle_vector) {
	const bool map = container == "map" || container == "unordered_map";
	const bool span = container == "span";
	std::string native_hash;
	bool standard = true;
	if (container == "map") {
		standard = has_policy(elements[2], "std::less", elements[0]) &&
			   has_policy(elements[3], "std::allocator", elements[0], elements[1]);
	} else if (container == "set") {
		standard = has_policy(elements[1], "std::less", elements[0]) &&
			   has_policy(elements[2], "std::allocator", elements[0]);
	} else if (container == "unordered_map") {
		standard = has_policy(elements[3], "std::equal_to", elements[0]) &&
			   has_policy(elements[4], "std::allocator", elements[0], elements[1]);
		if (standard && !has_policy(elements[2], "std::hash", elements[0])) {
			const auto *hash = elements[2].getCanonicalType()->getAsCXXRecordDecl();
			const auto *definition = hash == nullptr ? nullptr : hash->getDefinition();
			// The ABI carries entries only. Reconstruct policies that have no
			// state to preserve and can be constructed without arguments.
			standard = definition != nullptr && has_public_access(definition) &&
				   name_parts(definition).has_value() && definition->isEmpty() &&
				   definition->getNumBases() == 0 && !definition->hasUserDeclaredConstructor() &&
				   definition->hasSimpleDestructor();
			if (standard) {
				PrintingPolicy qualified = policy();
				qualified.FullyQualifiedName = true;
				native_hash = elements[2].getCanonicalType().getAsString(qualified);
			}
		}
	} else if (container != "array" && !span) {
		standard = has_policy(elements[1], "std::allocator", elements[0]);
	}

	if (!standard) {
		return std::unexpected("'" + display + "': custom collection allocators and policies are unsupported");
	}

	Type type;
	type.kind =
	    map || container == "set" || container == "list" || container == "deque" ? Kind::Accessor : Kind::Array;
	type.display = display;
	type.container = container;
	type.const_element = span && elements[0].isConstQualified();
	if (elements[0].isVolatileQualified() || (!span && elements[0].isConstQualified())) {
		return std::unexpected("'" + display + "': unsupported element qualifiers");
	}

	auto lower_element = [&]() -> std::expected<int, std::string> {
		if (map) {
			return lower_composite("pair", {elements[0], elements[1]}, display);
		}

		const QualType item_type = elements[0].getUnqualifiedType();
		if (handle_vector == HandleVector::Unsupported || container != "vector") {
			return lower_collection_element(item_type);
		}

		bool bad_deleter = false;
		const auto smart = smart_pointer(item_type, bad_deleter);
		if (handle_vector == HandleVector::Borrowed && !smart) {
			const QualType object = item_type->isPointerType() ? item_type->getPointeeType() : item_type;
			if (object->isRecordType() && !object.hasQualifiers()) {
				auto id = lower_value_inner(object);
				if (id && out_.types[static_cast<size_t>(*id)].kind == Kind::Class) {
					type.borrowed_vector = true;
					type.contract_key = "borrowed-vector";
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

		if (!smart || smart->first != Form::SharedPtr || smart->second.hasQualifiers()) {
			if (handle_vector == HandleVector::Borrowed) {
				return std::unexpected("a receiver-owned vector requires class elements");
			}

			if (handle_vector == HandleVector::Snapshot && item_type->isRecordType()) {
				auto value = lower_value_inner(item_type);
				if (value) {
					const auto &item = out_.types[static_cast<size_t>(*value)];
					if (item.kind == Kind::Class &&
					    out_.classes[static_cast<size_t>(item.decl)].copyable) {
						return value;
					}
				}
			}

			return lower_collection_element(item_type);
		}

		auto pointee = lower_value_inner(smart->second);
		if (!pointee) {
			return std::unexpected(pointee.error());
		}

		Type shared = out_.types[static_cast<size_t>(*pointee)];
		if (shared.kind != Kind::Class) {
			return std::unexpected("a shared pointer collection must contain class handles");
		}

		if (handle_vector == HandleVector::Borrowed) {
			type.borrowed_vector = true;
			type.contract_key = "borrowed-vector";
		}

		shared.container = "shared_ptr";
		shared.contract_key = "shared-vector-element";
		shared.cxx = "std::shared_ptr<" + shared.cxx + ">";
		return intern(std::move(shared));
	};

	auto element = lower_element();
	if (!element) {
		return std::unexpected(element.error());
	}

	const Type &item = out_.types[static_cast<size_t>(*element)];
	if (span && (item.kind != Kind::Scalar || item.dtype == Dtype::Bool)) {
		return std::unexpected("'" + display + "': span requires a non-boolean scalar element");
	}

	if (item.kind == Kind::Class) {
		type.kind = Kind::Accessor;
	}

	type.args.push_back(*element);
	type.view = item.view;
	type.mutable_pointees = item.mutable_pointees;
	type.retained_pointees = item.retained_pointees;
	type.contract_key += item.contract_key;
	type.cxx = "std::" + container + "<";
	if (map) {
		type.cxx += out_.types[static_cast<size_t>(item.args[0])].cxx + ", " +
			    out_.types[static_cast<size_t>(item.args[1])].cxx;
		if (!native_hash.empty()) {
			type.cxx += ", " + native_hash;
		}
	} else {
		type.cxx += std::string(type.const_element ? "const " : "") + item.cxx;
	}

	if (container == "array" || span) {
		const auto extent = spec->getTemplateArgs()[1].getAsIntegral();
		if (!span || !extent.isAllOnes()) {
			// GDecl integers are signed OCaml ints.
			if (extent.getActiveBits() > 62) {
				return std::unexpected("'" + display + "': extent exceeds the GAD integer range");
			}

			type.extent = extent.getZExtValue();
			type.cxx += ", " + std::to_string(*type.extent);
		}
	}

	type.cxx += ">";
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
		if (const auto *spec = dyn_cast<ClassTemplateSpecializationDecl>(rd);
		    spec != nullptr && sm().isInSystemHeader(rd->getLocation())) {
			const std::string name = std_name(spec->getSpecializedTemplate());
			const auto elements = template_types(spec);
			if (name == "std::basic_string" && elements.size() >= 1 && is_char(elements[0])) {
				Type type;
				type.kind = Kind::String;
				type.cxx = "std::string";
				type.display = "std::string";
				return intern(std::move(type));
			}

			if (name == "std::basic_string_view" && elements.size() >= 1 && is_char(elements[0])) {
				Type type;
				type.kind = Kind::String;
				type.cxx = "std::string_view";
				type.display = "std::string_view";
				type.view = true;
				return intern(std::move(type));
			}

			if (name == "std::optional" && elements.size() == 1) {
				return lower_composite("optional", elements, written);
			}

			if (name == "std::variant" && !elements.empty()) {
				return lower_composite("variant", elements, written);
			}

			if ((name == "std::pair" && elements.size() == 2) || name == "std::tuple") {
				return lower_composite(name == "std::pair" ? "pair" : "tuple", elements, written);
			}

			if (name == "std::vector" || name == "std::array" || name == "std::span" ||
			    name == "std::map" || name == "std::unordered_map" || name == "std::list" ||
			    name == "std::deque" || name == "std::set") {
				return lower_collection(name.substr(5), spec, elements, written, handle_vector);
			}

			if (name == "std::function") {
				return lower_callback(
				    elements.empty() ? nullptr : elements.front()->getAs<FunctionProtoType>(), written);
			}

			return std::unexpected("'" + written + "': the standard type " + name + " is not supported");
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

std::expected<int, std::string> Lowering::lower_value(QualType t) {
	auto id = lower_value_inner(t);
	if (id && out_.types[static_cast<size_t>(*id)].kind == Kind::Callback) {
		return std::unexpected("a callback must be a direct parameter or result");
	}

	if (id && out_.types[static_cast<size_t>(*id)].container == "span") {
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

std::optional<std::pair<Form, QualType>> Lowering::smart_pointer(QualType t, bool &unsupported_deleter) const {
	const CXXRecordDecl *rd = t.getCanonicalType()->getAsCXXRecordDecl();
	const auto *spec = rd != nullptr ? dyn_cast<ClassTemplateSpecializationDecl>(rd) : nullptr;
	if (spec == nullptr || !sm().isInSystemHeader(rd->getLocation())) {
		return std::nullopt;
	}

	const std::string name = std_name(spec->getSpecializedTemplate());
	const auto elements = template_types(spec);
	if (name == "std::unique_ptr" && !elements.empty()) {
		if (elements.size() > 1) {
			const CXXRecordDecl *deleter = elements[1]->getAsCXXRecordDecl();
			if (deleter == nullptr || !isa<ClassTemplateSpecializationDecl>(deleter) ||
			    std_name(cast<ClassTemplateSpecializationDecl>(deleter)->getSpecializedTemplate()) !=
				"std::default_delete") {
				unsupported_deleter = true;
			}
		}

		return std::pair{Form::UniquePtr, elements[0]};
	}

	if (name == "std::shared_ptr" && elements.size() == 1) {
		return std::pair{Form::SharedPtr, elements[0]};
	}

	if (name == "std::weak_ptr" && elements.size() == 1) {
		return std::pair{Form::WeakPtr, elements[0]};
	}

	return std::nullopt;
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

	bool bad_deleter = false;
	if (auto smart = smart_pointer(base, bad_deleter)) {
		if (bad_deleter) {
			return std::unexpected("'" + use.display +
					       "': a unique_ptr with a custom deleter is not supported");
		}

		if (smart->second.isVolatileQualified()) {
			return std::unexpected("'" + use.display +
					       "': volatile smart-pointer pointees are unsupported");
		}

		const bool by_value = form == Form::Value;
		const bool copyable = smart->first != Form::UniquePtr;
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
		const bool shared_inout = !result && form == Form::LRef && smart->first == Form::SharedPtr &&
					  !smart->second.hasQualifiers() && !input_copy;
		if (!by_value && !copy_reference && !shared_inout) {
			return std::unexpected("'" + use.display +
					       (copyable && form == Form::LRef
						    ? "': a mutable smart-pointer reference needs dir=in to "
						      "pass "
						      "a copy without write-back"
						    : "': this smart-pointer form must be passed by value"));
		}

		auto pointee = lower_value_inner(smart->second.getUnqualifiedType());
		if (!pointee) {
			return std::unexpected(pointee.error());
		}

		const Type &item = out_.types[static_cast<size_t>(*pointee)];
		if (smart->first == Form::SharedPtr && smart->second.isConstQualified() &&
		    (item.kind == Kind::Array || item.kind == Kind::Accessor) && !contains_view(*pointee) &&
		    !contains_pointer(*pointee) && item.container != "span") {
			Type optional;
			optional.kind = Kind::Optional;
			optional.container = "shared_const_collection";
			optional.cxx = "std::shared_ptr<const " + item.cxx + ">";
			optional.display = use.display;
			optional.args.push_back(*pointee);
			use.type = intern(std::move(optional));
			use.form = result ? Form::Value : form;
			return use;
		}

		if (smart->second.isConstQualified() || item.kind != Kind::Class) {
			return std::unexpected("'" + use.display +
					       "': a smart pointer must own a mutable class or "
					       "share a const collection");
		}

		if (shared_inout) {
			use.type = shared_handle_value(*pointee);
			use.form = Form::LRef;
		} else {
			use.type = *pointee;
			use.form = smart->first;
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

	if (out_.types[static_cast<size_t>(*id)].container == "span" && form != Form::Value &&
	    form != Form::ConstLRef) {
		return std::unexpected("'" + use.display + "': pass a span by value or const reference");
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
