#include "api/containers.hpp"

#include <algorithm>
#include <iterator>
#include <map>
#include <set>

#include "emission/symbol.hpp"

namespace xport {

namespace {

// How the handle class of a self-contained standard container is named after it, or nothing if it has none.
std::optional<std::string> handle_name(const Extraction &model, int type) {
	const Type &t = model.types[static_cast<size_t>(type)];
	if (t.borrowed_vector || t.view || t.mutable_pointees || t.retained_pointees) {
		return std::nullopt;
	}

	switch (t.kind) {
	case Kind::Scalar:
		return dtype_name(t.dtype);
	case Kind::String:
		return t.shape == "text"
			   ? std::optional<std::string>(t.container == "basic_string" ? "str" : t.container)
			   : std::nullopt;
	case Kind::Tuple: // a map's entry
		if (!t.pair) {
			return std::nullopt;
		}

		break;
	case Kind::Array:
	case Kind::Accessor:
		if (t.shape == "view") {
			return std::nullopt;
		}

		break;
	default:
		return std::nullopt;
	}

	std::string name = t.kind == Kind::Tuple ? "" : t.container;
	for (int arg : t.args) {
		const auto element = handle_name(model, arg);
		if (!element) {
			return std::nullopt;
		}

		name += (name.empty() ? "" : "_") + *element;
	}

	return t.extent ? name + "_" + std::to_string(*t.extent) : name;
}

bool is_container(const Extraction &model, int type) {
	const Kind kind = model.types[static_cast<size_t>(type)].kind;
	return (kind == Kind::Array || kind == Kind::Accessor) && handle_name(model, type).has_value();
}

// The container a parameter lets the library modify: `T &` or `T *`.
std::optional<int> mutated_container(const Extraction &model, const Parameter &p) {
	if (p.dir != Dir::InOut || !p.use.constraints.empty()) {
		return std::nullopt;
	}

	const Type &t = model.types[static_cast<size_t>(p.use.type)];
	if (p.use.form == Form::LRef && is_container(model, p.use.type)) {
		return p.use.type;
	}

	if (t.kind == Kind::Pointer && !t.callback_inout && t.indirection.extent == ExtentKind::One &&
	    t.indirection.writable && is_container(model, t.args[0])) {
		return t.args[0];
	}

	return std::nullopt;
}

// Only a result that can't refer into an argument's temporary copy.
bool is_member_reference(const Extraction &model, const Function &f) {
	return f.kind == FunctionKind::Method && (f.ret.form == Form::LRef || f.ret.form == Form::ConstLRef) &&
	       f.ret.constraints.empty() && is_container(model, f.ret.type) &&
	       std::ranges::all_of(f.params, [&](const Parameter &p) {
		       return p.use.form == Form::Value &&
			      model.types[static_cast<size_t>(p.use.type)].kind == Kind::Scalar;
	       });
}

class Containers {
public:
	explicit Containers(Extraction &model) : model_(model) {}

	// The handle class for one vector type, with its constructor and bulk copies.
	int handle_type(int vector_type) {
		const Type array = model_.types[static_cast<size_t>(vector_type)];
		if (const auto found = handles_.find(array.cxx); found != handles_.end()) {
			return found->second;
		}

		ClassDecl cls;
		cls.name = *handle_name(model_, vector_type);
		cls.cxx = array.cxx.starts_with("::") ? array.cxx : "::" + array.cxx;
		cls.copyable = true;
		const int owner = static_cast<int>(model_.classes.size());
		model_.classes.push_back(cls);

		Type handle;
		handle.kind = Kind::Class;
		handle.cxx = array.cxx;
		handle.display = cls.name;
		handle.decl = owner;
		const int type = add_type(std::move(handle));
		handles_.emplace(array.cxx, type);

		Function create = member(cls.name, owner, FunctionKind::Ctor, "new");
		create.params.push_back(values_parameter(vector_type, Form::Value));
		create.ret = use_of(type, Form::UniquePtr, cls.name);
		added_.push_back(std::move(create));

		Function values = member(cls.name, owner, FunctionKind::Method, "values");
		values.const_method = true;
		values.helper = array.cxx;
		values.ret = use_of(vector_type, Form::Value, array.display);
		added_.push_back(std::move(values));

		Function assign = member(cls.name, owner, FunctionKind::Method, "assign");
		assign.helper = "xport::assign_container";
		assign.params.push_back(values_parameter(vector_type, Form::ConstLRef));
		assign.ret = use_of(unit_type(), Form::Value, "void");
		added_.push_back(std::move(assign));
		return type;
	}

	void add_sibling(const Function &f) {
		Function sibling = f;
		sibling.name = f.name + "_ref";
		if (sibling.native_name.empty()) {
			sibling.native_name = f.name;
		}

		for (Parameter &p : sibling.params) {
			const auto container = mutated_container(model_, p);
			if (!container) {
				continue;
			}

			const bool pointer = model_.types[static_cast<size_t>(p.use.type)].kind == Kind::Pointer;
			const bool nullable = model_.types[static_cast<size_t>(p.use.type)].indirection.nullable;
			p.use.type = handle_type(*container);
			p.use.form = pointer ? Form::Pointer : Form::LRef;
			p.use.display = model_.types[static_cast<size_t>(p.use.type)].display;
			p.use.access = {Own::Borrowed, ParentKind::Unknown, 0, true, pointer && nullable};
			p.use.why = "a handle to the caller's container, changed in place";
			p.dir = Dir::In;
		}

		if (is_member_reference(model_, f)) {
			sibling.ret.type = handle_type(f.ret.type);
			sibling.ret.display = model_.types[static_cast<size_t>(sibling.ret.type)].display;
			sibling.ret.access = {Own::Borrowed, ParentKind::Self, 0, f.ret.form == Form::LRef, false};
			sibling.ret.why = "a handle to the receiver's container";
			sibling.ret.layout = Layout::Default;
		}

		added_.push_back(std::move(sibling));
	}

	void finish() { std::ranges::move(added_, std::back_inserter(model_.functions)); }

private:
	int add_type(Type type) {
		model_.types.push_back(std::move(type));
		return static_cast<int>(model_.types.size()) - 1;
	}

	int unit_type() {
		const auto found = std::ranges::find(model_.types, Kind::Unit, &Type::kind);
		if (found != model_.types.end()) {
			return static_cast<int>(found - model_.types.begin());
		}

		Type unit;
		unit.cxx = "void";
		unit.display = "void";
		return add_type(std::move(unit));
	}

	static TypeUse use_of(int type, Form form, const std::string &display) {
		TypeUse use;
		use.type = type;
		use.form = form;
		use.display = display;
		use.why = "a container handle";
		return use;
	}

	static Parameter values_parameter(int vector_type, Form form) {
		Parameter p;
		p.name = "values";
		p.use = use_of(vector_type, form, "values");
		p.use.why = "copied into the handle";
		return p;
	}

	static Function member(const std::string &class_name, int owner, FunctionKind kind, const std::string &name) {
		Function f;
		f.name = name;
		f.scope = {class_name};
		f.kind = kind;
		f.owner = owner;
		return f;
	}

	Extraction &model_;
	std::map<std::string, int> handles_;
	std::vector<Function> added_;
};

} // namespace

void add_container_handles(Extraction &model) {
	std::set<std::string> names;
	for (const Function &f : model.functions) {
		names.insert(f.qualified_name());
	}

	Containers containers(model);
	const size_t count = model.functions.size();
	for (size_t i = 0; i < count; i++) {
		const Function &f = model.functions[i];
		if ((f.kind != FunctionKind::Free && f.kind != FunctionKind::Method) ||
		    names.contains(f.qualified_name() + "_ref")) {
			continue;
		}

		if (is_member_reference(model, f) || std::ranges::any_of(f.params, [&](const Parameter &p) {
			    return mutated_container(model, p).has_value();
		    })) {
			const Function original = f; // handle_type appends to the model
			containers.add_sibling(original);
		}
	}

	containers.finish();
}

} // namespace xport
