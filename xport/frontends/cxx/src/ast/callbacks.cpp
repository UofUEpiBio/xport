#include "lowering.hpp"

#include <clang/AST/QualTypeNames.h>

#include "declarations.hpp"

#include <algorithm>

namespace xport::ast {

std::expected<void, std::string> Lowering::resolve_callable_use(TypeUse &use) {
	if (out_.types[static_cast<size_t>(use.type)].kind != Kind::Callback) {
		return {};
	}

	const auto &c = context_signature_;
	CallbackSite site;
	site.declaration = c.declaration;
	site.instance = c.instance;
	site.parameter = c.parameter;
	site.where = where_now();
	contracts::FactSet stated;
	if (const auto it = c.inline_callbacks.find(c.parameter + "#"); it != c.inline_callbacks.end()) {
		stated = it->second;
	}

	auto contract = callback_contracts_.resolve(site, stated);
	if (!contract) {
		return std::unexpected(contract.error());
	}

	use.invocation = std::move(*contract);
	return {};
}

bool Lowering::callback_result_has_view(int id) const {
	const Type &type = out_.types[static_cast<size_t>(id)];
	return type.view || type.shape == "view" ||
	       std::ranges::any_of(type.args, [&](int child) { return callback_result_has_view(child); });
}

void Lowering::collect_pointers(const std::vector<Type> &types, int id, std::vector<const Type *> &out) {
	const Type &t = types[static_cast<size_t>(id)];
	if (t.kind == Kind::Pointer) {
		out.push_back(&t);
	}

	for (int child : t.args) {
		collect_pointers(types, child, out);
	}
}

std::optional<std::expected<int, std::string>> Lowering::lower_callback_handle(QualType param) {
	const bool pointer = param->isPointerType();
	if (!pointer && !param->isLValueReferenceType()) {
		return std::nullopt;
	}

	const QualType target = param->getPointeeType();
	const auto *record = target->getAsCXXRecordDecl();
	if (record == nullptr || sm().isInSystemHeader(record->getLocation())) {
		return std::nullopt;
	}

	auto id = lower_value_inner(target.getUnqualifiedType());
	if (!id || out_.types[static_cast<size_t>(*id)].kind != Kind::Class) {
		return std::nullopt;
	}

	if (target.isVolatileQualified()) {
		return std::unexpected("cannot borrow a volatile class");
	}

	if (context_signature_.input) {
		const auto &context = context_signature_;
		const std::string path = join(context.path, ".");
		auto site = site_here(path);
		site.pointee = PointeeClass::Class;
		site.reference = !pointer;
		site.pointee_const = target.isConstQualified();
		PointerFacts facts;
		if (auto it = context.inline_facts.find(context.parameter + "#" + path);
		    it != context.inline_facts.end()) {
			facts = it->second;
		}

		auto contract = pointer_contracts_.resolve_handle(site, facts);
		if (!contract) {
			return std::unexpected(contract.error());
		}

		if (contract->lifetime != Lifetime::Call) {
			return std::unexpected("a callback can borrow an input handle for "
					       "its invocation only");
		}
	}

	Type handle = out_.types[static_cast<size_t>(*id)];
	handle.callback_handle = pointer ? CallbackHandleForm::Pointer : CallbackHandleForm::Reference;
	handle.const_element = target.isConstQualified();
	handle.cxx += target.isConstQualified() ? " const" : "";
	handle.cxx += pointer ? " *" : " &";
	handle.display = param.getAsString(policy());
	return intern(std::move(handle));
}

std::optional<std::expected<int, std::string>>
Lowering::lower_callback_borrowed_result(QualType result, const FunctionProtoType *signature) {
	if (!result->isPointerType() || !context_signature_.active) {
		return std::nullopt;
	}

	const QualType object = result->getPointeeType();
	const auto *record = object->getAsCXXRecordDecl();
	if (!record || sm().isInSystemHeader(record->getLocation())) {
		return std::nullopt;
	}

	auto id = lower_value_inner(object.getUnqualifiedType());
	if (!id || out_.types[static_cast<size_t>(*id)].kind != Kind::Class) {
		return std::nullopt;
	}

	const auto &context = context_signature_;
	const auto path = join(context.path, ".");
	PointerFacts facts;
	if (auto it = context.inline_facts.find(context.parameter + "#" + path); it != context.inline_facts.end()) {
		facts = it->second;
	}

	auto parent = pointer_contracts_.callback_result_parent(site_here(path), facts);
	if (!parent) {
		return std::unexpected(parent.error());
	}

	if (object.isVolatileQualified() || *parent >= signature->getNumParams()) {
		return std::unexpected("invalid parent or volatile pointee for borrowed callback result");
	}

	const QualType parameter = signature->getParamType(static_cast<unsigned>(*parent));
	if (!parameter->isLValueReferenceType() && !parameter->isPointerType()) {
		return std::unexpected("a borrowed callback result needs a class "
				       "reference or pointer as parent");
	}

	auto owner = lower_value_inner(parameter->getPointeeType().getUnqualifiedType());
	if (!owner || out_.types[static_cast<size_t>(*owner)].kind != Kind::Class) {
		return std::unexpected("a borrowed callback result needs a class handle as parent");
	}

	Type handle = out_.types[static_cast<size_t>(*id)];
	handle.callback_handle = CallbackHandleForm::BorrowedResult;
	handle.callback_parent = *parent;
	handle.const_element = object.isConstQualified();
	handle.cxx += object.isConstQualified() ? " const *" : " *";
	handle.display = result.getAsString(policy());
	handle.contract_key = "borrowed-callback-result:" + std::to_string(*parent);
	return intern(std::move(handle));
}

std::optional<std::expected<int, std::string>> Lowering::lower_callback_class_result(QualType result) {
	if (!result->isRecordType()) {
		return std::nullopt;
	}

	const auto smart = smart_pointer(result);
	const QualType target = smart ? smart->pointee : result;
	if (target.hasQualifiers() || (smart && smart->form == Form::WeakPtr)) {
		return std::unexpected("unsupported callback result ownership");
	}

	auto id = lower_value_inner(target);
	if (!id || out_.types[static_cast<size_t>(*id)].kind != Kind::Class) {
		return std::nullopt;
	}

	Type handle = out_.types[static_cast<size_t>(*id)];
	if (!smart) {
		if (!out_.classes[static_cast<size_t>(handle.decl)].copyable) {
			return std::unexpected("a class returned by value from a callback must be copyable");
		}

		handle.callback_handle = CallbackHandleForm::Value;
	} else {
		handle.callback_handle =
		    smart->form == Form::UniquePtr ? CallbackHandleForm::Unique : CallbackHandleForm::Shared;
		auto holder = holder_of(*smart, handle.cxx);
		if (!holder) {
			return std::unexpected(holder.error());
		}

		handle.cxx = *holder;
	}

	handle.display = result.getAsString(policy());
	handle.contract_key = "callback-result";
	return intern(std::move(handle));
}

int Lowering::shared_handle_value(int pointee, const std::string &holder) {
	Type handle = out_.types[static_cast<size_t>(pointee)];
	handle.value_handle = true;
	handle.contract_key = "value-handle";
	const int child = intern(std::move(handle));
	Type value;
	value.kind = Kind::Optional;
	value.container = "shared_handle";
	value.contract_key = "shared-value";
	value.cxx = holder;
	value.display = holder;
	value.args = {child};
	return intern(std::move(value));
}

std::expected<int, std::string> Lowering::lower_callback_inout(QualType param) {
	const QualType target = param->getPointeeType().getUnqualifiedType();
	const auto smart = smart_pointer(target);
	std::expected<int, std::string> id = [&]() -> std::expected<int, std::string> {
		if (smart && smart->form == Form::SharedPtr && !smart->pointee.hasQualifiers()) {
			auto child = lower_value_inner(smart->pointee);
			if (child && out_.types[static_cast<size_t>(*child)].kind == Kind::Class) {
				auto holder = holder_of(*smart, out_.types[static_cast<size_t>(*child)].cxx);
				if (!holder) {
					return std::unexpected(holder.error());
				}

				return shared_handle_value(*child, *holder);
			}
		}

		return lower_value(target);
	}();

	if (!id) {
		return std::unexpected(id.error());
	}

	if (contains_view(*id) || contains_pointer(*id)) {
		return std::unexpected("a mutable callback reference needs a self-contained value");
	}

	const Type &item = out_.types[static_cast<size_t>(*id)];
	Type ref;
	ref.kind = Kind::Pointer;
	ref.cxx = item.cxx + " &";
	ref.display = param.getAsString(policy());
	ref.args = {*id};
	ref.callback_inout = true;
	ref.indirection.writable = true;
	ref.indirection.why = "callback reference copies changes back before the invocation returns";
	ref.contract_key = "callback-inout";
	return intern(std::move(ref));
}

std::expected<int, std::string> Lowering::lower_callback(const FunctionProtoType *signature, const std::string &display,
							 QualType declared) {
	if (signature == nullptr || signature->isVariadic()) {
		return std::unexpected("unsupported callback signature");
	}

	// An override's signature is its method's, whose qualifiers are not the callback's.
	const bool callable = !declared.isNull();
	if (callable && signature->isNothrow()) {
		return std::unexpected("a noexcept callable cannot report a callback's error, which is thrown");
	}

	if (callable && signature->getRefQualifier() != clang::RQ_None) {
		return std::unexpected("a ref-qualified callable is not supported: a callback may be called again");
	}

	Type callback;
	callback.kind = Kind::Callback;
	callback.display = display;
	const bool consumer_implements = context_signature_.input;
	const auto result = signature->getReturnType();
	std::expected<int, std::string> return_type = unit();
	if (!result->isVoidType()) {
		PathStep step(context_signature_, "result", consumer_implements);
		if (auto borrowed = lower_callback_borrowed_result(result, signature)) {
			return_type = std::move(*borrowed);
		} else if (auto handle = lower_callback_class_result(result)) {
			return_type = std::move(*handle);
		} else {
			return_type = result->isPointerType() ? lower_pointer(result) : lower_value(result);
		}
	}

	if (!return_type || callback_result_has_view(*return_type)) {
		return std::unexpected("a callback result must be void or a self-contained value" +
				       (return_type ? "" : ": " + return_type.error()));
	}

	callback.args.push_back(*return_type);
	std::vector<const Type *> pointers;
	collect_pointers(out_.types, *return_type, pointers);
	for (const Type *pointer : pointers) {
		// The consumer's callable result is read by the provider after the
		// callable returns, so what it points at must be held by the callable or
		// live forever; a call has no end the callable can see.
		if (consumer_implements && pointer->indirection.lifetime == Lifetime::Call) {
			return std::unexpected(where_now() +
					       ", callback result: lifetime:call is not possible: the result "
					       "is read after the callback returns, so use lifetime:object "
					       "(held by the callable) or lifetime:program");
		}
	}

	size_t index = 0;
	for (QualType param : signature->param_types()) {
		PathStep step(context_signature_, "arg" + std::to_string(index++), !consumer_implements);
		QualType value = param.getNonReferenceType();
		const bool reference = param->isLValueReferenceType() && value.isConstQualified();
		std::expected<int, std::string> id;
		if (auto handle = lower_callback_handle(param)) {
			if (!*handle) {
				return std::unexpected("callback parameter: " + handle->error());
			}

			callback.args.push_back(**handle);
			callback.callback_params.push_back(out_.types[static_cast<size_t>(**handle)].cxx);
			continue;
		}

		if (param->isPointerType()) {
			id = lower_pointer(param);
		} else if (value.isVolatileQualified() || param->isRValueReferenceType()) {
			return std::unexpected("a callback parameter cannot be volatile or "
					       "an rvalue reference");
		} else if (param->isLValueReferenceType() && !reference) {
			id = lower_callback_inout(param);
		} else {
			id = lower_value(value.getUnqualifiedType());
		}

		if (!id) {
			return std::unexpected("callback parameter: " + id.error());
		}

		std::vector<const Type *> inner;
		collect_pointers(out_.types, *id, inner);
		for (const Type *pointer : inner) {
			if (!consumer_implements && pointer->indirection.lifetime != Lifetime::Call) {
				return std::unexpected(where_now() +
						       ": a returned callable's arguments live only for each "
						       "invocation, so their lifetime must be call");
			}
		}

		callback.args.push_back(*id);
		const auto &native = out_.types[static_cast<size_t>(*id)].cxx;
		callback.callback_params.push_back(reference ? native + " const &" : native);
	}

	const std::string composed = out_.types[static_cast<size_t>(*return_type)].cxx + "(" +
				     join(callback.callback_params, ", ") + ")" +
				     (callable && signature->isConst() ? " const" : "");
	const auto *record = declared.isNull() ? nullptr : declared->getAsCXXRecordDecl();
	const auto *spec = dyn_cast_or_null<ClassTemplateSpecializationDecl>(record);
	if (declared.isNull()) {
		callback.cxx = "std::function<" + composed + ">";
	} else if (spec != nullptr) {
		callback.cxx = std_name(spec->getSpecializedTemplate()) + "<" + composed + ">";
	} else {
		callback.cxx = TypeName::getFullyQualifiedName(declared, *context_, policy(), true);
	}

	for (int arg : callback.args) {
		callback.contract_key += out_.types[static_cast<size_t>(arg)].contract_key + ",";
		callback.retained_pointees |= out_.types[static_cast<size_t>(arg)].retained_pointees;
	}

	return intern(std::move(callback));
}

} // namespace xport::ast
