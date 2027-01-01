#include "emission/export_emit.hpp"

#include "api/form.hpp"

#include <algorithm>
#include <cctype>
#include <set>
#include <sstream>

#include "api/infer.hpp"
#include "emission/symbol.hpp"

namespace xport {

namespace {

std::string upper_identifier(const std::string &s) {
	std::string out;
	for (unsigned char c : s) {
		out += std::isalnum(c) ? static_cast<char>(std::toupper(c)) : '_';
	}

	return out;
}

std::string join(const std::vector<std::string> &parts, const std::string &separator) {
	std::string out;
	for (size_t i = 0; i < parts.size(); i++) {
		out += (i > 0 ? separator : "") + parts[i];
	}

	return out;
}

bool is_member(const Function &f) {
	return f.kind == FunctionKind::Method || f.kind == FunctionKind::Getter || f.kind == FunctionKind::Setter;
}

bool takes_input(const Parameter &p) { return p.dir != Dir::Out; }

bool gives_output(const Parameter &p) { return p.dir != Dir::In; }

bool is_pointer(Form form) { return traits_of(form).pointer; }

struct Shape {
	const Plan &plan;
	const Extraction &m;
	const Function &f;

	Kind kind_of(int type) const { return m.types[static_cast<size_t>(type)].kind; }
	std::string c_of(int type) const { return plan.gad_type(type).c_name; }
	bool has_result() const { return kind_of(f.ret.type) != Kind::Unit; }
	bool boxed(int type) const { return needs_release(kind_of(type)); }
	bool has_box() const {
		if (has_result() && boxed(f.ret.type)) {
			return true;
		}

		return std::ranges::any_of(f.params,
					   [&](const Parameter &p) { return gives_output(p) && boxed(p.use.type); });
	}
};

std::string prototype(const Plan &plan, size_t index) {
	const Function &f = plan.model().functions[index];
	const Shape shape{plan, plan.model(), f};
	std::vector<std::string> args;
	if (is_member(f)) {
		args.push_back("xp_handle self");
	}

	for (size_t i = 0; i < f.params.size(); i++) {
		if (takes_input(f.params[i])) {
			args.push_back(shape.c_of(f.params[i].use.type) + " a" + std::to_string(i));
		}
	}

	if (shape.has_result()) {
		args.push_back(shape.c_of(f.ret.type) + " *out");
	}

	for (size_t i = 0; i < f.params.size(); i++) {
		if (gives_output(f.params[i])) {
			args.push_back(shape.c_of(f.params[i].use.type) + " *out" + std::to_string(i));
		}
	}

	if (shape.has_box()) {
		args.push_back("xp_release *release");
	}

	args.push_back("xp_error **err");
	return "xp_status " + plan.symbols[index] + "(" + join(args, ", ") + ")";
}

std::string release_prototype(const Plan &plan, size_t class_index) {
	return "xp_status " + plan.release_symbols[class_index] + "(xp_handle self, xp_error **err)";
}

std::string signature_comment(const Plan &plan, const Function &f) {
	std::string out = f.ret.display + " " + f.qualified_name() + "(";
	for (size_t i = 0; i < f.params.size(); i++) {
		out += (i > 0 ? ", " : "") + f.params[i].use.display + " " + f.params[i].name;
	}

	(void)plan;

	return out + ")" + (f.const_method ? " const" : "");
}

class Convert {
	const Plan &plan_;
	const Extraction &m_;

public:
	explicit Convert(const Plan &plan) : plan_(plan), m_(plan.model()) {}

	std::string callback_converter(int id) const { return "xp_callback_codec_" + std::to_string(id) + "_adaptor"; }

	void emit_callback(std::ostringstream &o, int id, const Type &t) const {
		const std::string codec = "xp_callback_codec_" + std::to_string(id);
		o << "\nstruct " << codec << " {\n";
		for (size_t i = 0; i < t.args.size(); i++) {
			const int type = t.args[i];
			const auto &native = m_.types[static_cast<size_t>(type)];
			if (native.kind == Kind::Unit)
				continue;
			const std::string abi = plan_.gad_type(type).c_name;
			const std::string index =
			    i == 0 ? "" : "std::integral_constant<size_t, " + std::to_string(i - 1) + ">, ";
			const std::string role = i == 0 ? "result" : "arg";
			if (native.callback_inout) {
				const int child = native.args[0];
				const std::string &cpp = m_.types[static_cast<size_t>(child)].cxx;
				const std::string &c = plan_.gad_type(child).c_name;
				o << "\tstatic " << cpp << " &decode_arg(" << index << "const xp_callback_inout &in, "
				  << "xport::ResultStorage &inputs) {\n"
				  << "\t\tif (!in.value || !in.write) throw xport::Failure { "
				     "XP_ERR_INVALID_ARGUMENT, "
				  << "\"invalid writable callback argument\" };\n"
				  << "\t\tauto &value = *inputs.allocate<" << cpp << ">(1);\n"
				  << "\t\tvalue = " << from_c(child, "*static_cast<const " + c + " *>(in.value)")
				  << ";\n"
				  << "\t\tinputs.add_writeback([in, &value] "
				     "{\n\t\t\txport::ResultStorage strings;\n"
				  << "\t\t\t" << c << " out {};\n\t\t\t" << to_c(child, "value", "out") << "\n"
				  << "\t\t\txp_error *err = nullptr;\n"
				  << "\t\t\tconst auto status = in.write(in.context, &out, &err);\n"
				  << "\t\t\txport::check_accessor(status, "
				     "err);\n\t\t});\n\t\treturn "
				     "value;\n\t}\n";
				o << "\tstatic void encode_arg(" << index << cpp << " &value, xp_callback_inout &out, "
				  << "xport::ResultStorage &strings) {\n"
				  << "\t\tstrings.check_write_target(std::addressof(value));\n"
				  << "\t\tauto &initial = *strings.allocate<" << c << ">(1);\n\t\t"
				  << to_c(child, "value", "initial") << "\n"
				  << "\t\tout = { &initial, &value, [](void *context, const void "
				     "*updated, xp_error **err) {\n"
				  << "\t\t\treturn xport::guard(err, {}, [&] "
				     "{\n\t\t\t\txport::ResultStorage inputs;\n"
				  << "\t\t\t\txport::write_back(*static_cast<" << cpp << " *>(context), " << cpp << "("
				  << from_c(child, "*static_cast<const " + c + " *>(updated)")
				  << "));\n\t\t\t});\n\t\t} };\n\t}\n";
				continue;
			}

			if (native.callback_handle == CallbackHandleForm::Pointer ||
			    native.callback_handle == CallbackHandleForm::Reference) {
				const bool pointer = native.callback_handle == CallbackHandleForm::Pointer;
				const std::string cls = m_.classes[static_cast<size_t>(native.decl)].cxx;
				const std::string pointee = native.const_element ? "const " + cls : cls;
				const std::string info = "&" + plan_.type_symbols[static_cast<size_t>(native.decl)];
				o << "\tstatic " << native.cxx << " decode_arg(" << index << "const " << abi
				  << " &in, xport::ResultStorage &inputs) {\n\t\treturn " << (pointer ? "" : "*")
				  << "xport::pin_callback_argument<" << pointee << ">(in, " << info << ", "
				  << (pointer ? "true" : "false") << ", inputs, " << i - 1 << ", xp_pin<" << cls
				  << ">);\n\t}\n";
				o << "\tstatic void encode_arg(" << index << native.cxx << " v, " << abi
				  << " &out, xport::ResultStorage &strings) {\n\t\tout = "
				     "xport::borrow_callback_argument("
				  << (pointer ? "v" : "std::addressof(v)") << ", " << info << ", strings, " << i - 1
				  << ");\n\t}\n";
				continue;
			}

			if (native.callback_handle == CallbackHandleForm::BorrowedResult) {
				const auto &cls = m_.classes[static_cast<size_t>(native.decl)].cxx;
				const std::string info = "&" + plan_.type_symbols[static_cast<size_t>(native.decl)];
				o << "\tstatic " << native.cxx << " decode_result(const xp_callback_borrowed &in, "
				  << "xport::ResultStorage &, xport::ResultStorage "
				     "&args) {\n\t\treturn "
				  << "xport::read_borrowed_callback_result<" << (native.const_element ? "const " : "")
				  << cls << ">(in, " << info << ", args.callback_parent(" << native.callback_parent
				  << "));\n\t}\n";
				o << "\tstatic void encode_result(" << native.cxx << " v, xp_callback_borrowed &out, "
				  << "xport::ResultStorage &strings, xport::ResultStorage "
				     "&args) {\n\t\tout = "
				  << "xport::write_borrowed_callback_result(v, " << info << ", "
				  << native.callback_parent << ", args.callback_parent(" << native.callback_parent
				  << "), strings);\n\t}\n";
				continue;
			}

			if (native.callback_handle) {
				const std::string cls = m_.classes[static_cast<size_t>(native.decl)].cxx;
				const std::string info = "&" + plan_.type_symbols[static_cast<size_t>(native.decl)];
				const bool shared = native.callback_handle == CallbackHandleForm::Shared;
				const bool value = native.callback_handle == CallbackHandleForm::Value;
				const char *take = [](CallbackHandleForm form) {
					switch (form) {
					case CallbackHandleForm::Value:
						return "take_value";
					case CallbackHandleForm::Shared:
						return "take_shared";
					case CallbackHandleForm::Unique:
						return "take_unique";
					case CallbackHandleForm::Pointer:
					case CallbackHandleForm::Reference:
					case CallbackHandleForm::BorrowedResult:
						std::unreachable(); // emitted above
					}

					std::unreachable();
				}(*native.callback_handle);

				const std::string taken =
				    std::string("xport::") + take + "<" + cls + ">(in.value, " + info + ")";
				const std::string from =
				    value ? taken
				    : shared
					? "xport::take_pointer<" + native.cxx + ", " + cls + ">(in.value, " + info + ")"
					: "xport::from_unique<" + native.cxx + ">(" + taken + ")";
				const std::string held =
				    value ? "std::make_unique<" + cls + ">(std::move_if_noexcept(v))"
					  : std::string("xport::") + (shared ? "to_shared" : "to_unique") +
						"(std::move(v))";
				o << "\tstatic " << native.cxx << " decode_result(const " << abi
				  << " &in, xport::ResultStorage &, xport::ResultStorage &) {\n\t\treturn " << from
				  << ";\n\t}\n";
				o << "\tstatic void encode_result(" << native.cxx << " v, " << abi
				  << " &out, xport::ResultStorage &strings, xport::ResultStorage "
				     "&) {\n\t\tout = xport::own_callback_result<"
				  << (shared ? "true" : "false") << ">(" << held << ", " << info
				  << ", strings);\n\t}\n";
				continue;
			}

			const char *result_args = i == 0 ? ", xport::ResultStorage &" : "";
			o << "\tstatic " << native.cxx << " decode_" << role << "(" << index << "const " << abi
			  << " &in, [[maybe_unused]] xport::ResultStorage &inputs" << result_args << ") {\n\t\treturn "
			  << from_c(type, "in") << ";\n\t}\n";
			o << "\tstatic void encode_" << role << "(" << index << native.cxx << " const &v, " << abi
			  << " &out, [[maybe_unused]] xport::ResultStorage &strings" << result_args << ") {\n\t\t"
			  << to_c(type, "v", "out") << "\n\t}\n";
		}

		o << "};\n";
		std::vector<std::string> abi;
		for (size_t i = 1; i < t.args.size(); i++)
			abi.push_back(plan_.gad_type(t.args[i]).c_name);
		o << "using " << codec << "_adaptor = xport::Callback<" << t.cxx << ", "
		  << plan_.gad_type(t.args[0]).c_name << "(" << join(abi, ", ") << "), " << codec << ">;\n";
	}

	std::string from_c(int type, const std::string &expr) const {
		const Type &t = m_.types[static_cast<size_t>(type)];
		switch (t.kind) {
		case Kind::Scalar:
			return t.dtype == Dtype::Bool ? "(" + expr + " != 0)"
						      : "static_cast<" + t.cxx + ">(" + expr + ")";
		case Kind::Enum:
			return "static_cast<" + t.cxx + ">(" + expr + ")";
		case Kind::String:
			return "xport::adapt<" + t.cxx + ">::build(xport::view_of(" + expr + "))";
		case Kind::Struct:
		case Kind::Optional:
		case Kind::Pointer:
		case Kind::Variant:
		case Kind::Tuple:
		case Kind::Array:
		case Kind::Accessor:
			return "from_c_" + std::to_string(type) + "(" + expr + ", inputs)";
		case Kind::Callback:
			return callback_converter(type) + "::from_c(" + expr + ")";
		case Kind::Class:
			if (t.value_handle) {
				return "xport::take_value<" + t.cxx + ">((" + expr + ").value, &" +
				       plan_.type_symbols[static_cast<size_t>(t.decl)] + ")";
			}

			std::unreachable();
		case Kind::Unit:
			break;
		}

		return "/* not a value */";
	}

	std::string to_c(int type, const std::string &value, const std::string &out) const {
		const Type &t = m_.types[static_cast<size_t>(type)];
		switch (t.kind) {
		case Kind::Scalar:
			return out + " = " +
			       (t.dtype == Dtype::Bool ? "static_cast<uint8_t>((" + value + ") ? 1 : 0)"
						       : "static_cast<" + c_type(t.dtype) + ">(" + value + ")") +
			       ";";
		case Kind::Enum:
			return out + " = static_cast<int64_t>(" + value + ");";
		case Kind::String:
			return out + " = strings.copy(xport::adapt<" + t.cxx + ">::read(" + value + "));";
		case Kind::Struct:
		case Kind::Optional:
		case Kind::Pointer:
		case Kind::Variant:
		case Kind::Tuple:
		case Kind::Array:
		case Kind::Accessor:
			return "to_c_" + std::to_string(type) + "(" + value + ", " + out + ", strings);";
		case Kind::Callback:
			return out + " = " + callback_converter(type) + "::to_c(" + value + ");";
		case Kind::Class:
			if (t.value_handle) {
				return out + " = xport::own_callback_result<true>(std::make_shared<" + t.cxx + ">(" +
				       value + "), &" + plan_.type_symbols[static_cast<size_t>(t.decl)] + ", strings);";
			}

			std::unreachable();
		case Kind::Unit:
			break;
		}

		return "/* not a value */";
	}

	void emit(std::ostringstream &o) const {
		for (size_t i = 0; i < m_.types.size(); i++) {
			const Type &t = m_.types[i];
			if (plan_.gad_of[i] < 0 || t.callback_inout || t.borrowed_vector ||
			    (t.kind != Kind::Struct && t.kind != Kind::Optional && t.kind != Kind::Pointer &&
			     t.kind != Kind::Variant && t.kind != Kind::Tuple && t.kind != Kind::Array &&
			     t.kind != Kind::Accessor)) {
				continue;
			}

			emit_one(o, static_cast<int>(i));
		}

		for (size_t i = 0; i < m_.types.size(); i++) {
			if (plan_.gad_of[i] >= 0 && m_.types[i].kind == Kind::Callback) {
				emit_callback(o, static_cast<int>(i), m_.types[i]);
			}
		}
	}

private:
	static const char *arena_of(const Indirection &ind) {
		return ind.lifetime == Lifetime::Program ? "xport::program_storage()" : "inputs";
	}

	void emit_pointer(std::ostringstream &o, int id, const Type &t) const {
		const Indirection &ind = t.indirection;
		const int pointee = t.args[0];
		const Type &item = m_.types[static_cast<size_t>(pointee)];
		const std::string c = plan_.gad_type(id).c_name;
		const std::string n = std::to_string(id);
		const std::string element_c = plan_.gad_type(pointee).c_name;
		const std::string dtype =
		    item.kind == Kind::Scalar ? "XP_" + upper_identifier(dtype_name(item.dtype)) : "XP_RECORD";
		const std::string arena = arena_of(ind);
		const bool one = ind.extent == ExtentKind::One;
		const std::string &pointer = t.cxx;
		o << "\n[[maybe_unused]] static " << pointer << "\nfrom_c_" << n << "([[maybe_unused]] const " << c
		  << " &in, [[maybe_unused]] xport::ResultStorage &inputs) {\n";
		if (one) {
			o << "\tif (in.has_value == 0) {\n";
			if (ind.nullable) {
				o << "\t\treturn nullptr;\n";
			} else {
				o << "\t\tthrow xport::Failure { XP_ERR_INVALID_ARGUMENT, \"a "
				     "pointer "
				     "that is never null was null\" };\n";
			}

			o << "\t}\n\tauto *value = " << arena << ".allocate<" << item.cxx << ">(1);\n"
			  << "\t*value = " << from_c(pointee, "in.value") << ";\n\treturn value;\n}\n";
		} else {
			const bool nul = ind.extent == ExtentKind::NulTerminated;
			o << "\tconst size_t count = xport::array_size(in, " << dtype << ");\n";
			if (ind.extent == ExtentKind::Count) {
				o << "\txport::check_extent(count, " << ind.count << ");\n";
			}

			o << "\tauto *data = " << arena << ".allocate<" << item.cxx << ">(count" << (nul ? " + 1" : "")
			  << ");\n\tfor (size_t i = 0; i < count; ++i) {\n\t\tdata[i] = "
			  << from_c(pointee, "xport::array_element<" + element_c + ">(in, i)") << ";\n";
			if (nul) {
				o << "\t\tif (data[i] == static_cast<" << item.cxx
				  << ">(0)) {\n\t\t\tthrow xport::Failure { "
				     "XP_ERR_INVALID_ARGUMENT, "
				  << "\"a nul-terminated buffer contains its terminator\" "
				     "};\n\t\t}\n";
			}

			o << "\t}\n\treturn data;\n}\n";
		}

		if (!one) {
			o << "\n[[maybe_unused]] static void to_c_" << n << "_n(" << pointer << " v, size_t count, "
			  << c << " &out, xport::ResultStorage &strings);\n";
		}

		o << "\n[[maybe_unused]] static void\nto_c_" << n << "([[maybe_unused]] " << pointer << " const &v, "
		  << c << " &out, [[maybe_unused]] xport::ResultStorage &strings) {\n";
		if (one) {
			if (!ind.nullable) {
				o << "\tif (v == nullptr) throw xport::Failure { "
				     "XP_ERR_NULL_DEREF, "
				  << "\"expected a non-null pointee\" };\n";
			}

			o << "\tout = " << c
			  << " {};\n\tout.has_value = v != nullptr ? 1 : 0;\n\tif (v != nullptr) "
			     "{\n\t\t"
			  << to_c(pointee, "*v", "out.value") << "\n\t}\n}\n";
			return;
		}

		// A buffer is read back with the length it was given (`_n`) or the length
		// its contract declares.
		o << "\tsize_t count = 0;\n\tif (v == nullptr) {\n\t\tthrow xport::Failure "
		     "{ XP_ERR_INVALID_ARGUMENT, "
		  << "\"the provider returned a null buffer\" };\n\t}\n";
		if (ind.extent == ExtentKind::Count) {
			o << "\tcount = " << ind.count << ";\n";
		} else if (ind.extent == ExtentKind::NulTerminated) {
			o << "\twhile (v[count] != static_cast<" << item.cxx << ">(0)) {\n\t\t++count;\n\t}\n";
		}

		o << "\tto_c_" << n << "_n(v, count, out, strings);\n}\n";
		o << "\n[[maybe_unused]] static void\nto_c_" << n << "_n(" << pointer << " v, size_t count, " << c
		  << " &out, xport::ResultStorage &strings) {\n\tauto *data = "
		     "strings.allocate<"
		  << element_c << ">(count);\n\tfor (size_t i = 0; i < count; ++i) {\n\t\t"
		  << to_c(pointee, "v[i]", "data[i]") << "\n\t}\n\tout = xport::collection_array(data, count, " << dtype
		  << ", strings);\n}\n";
	}

	void emit_collection(std::ostringstream &o, int id, const Type &t) const {
		const int element = t.args[0];
		const Type &item = m_.types[static_cast<size_t>(element)];
		const std::string c = plan_.gad_type(id).c_name;
		if (item.kind == Kind::Class) {
			const bool shared = item.container == "shared_ptr";
			const ClassDecl &cls = m_.classes[static_cast<size_t>(item.decl)];
			const std::string info = "&" + plan_.type_symbols[static_cast<size_t>(item.decl)];
			o << "\n[[maybe_unused]] static " << t.cxx << " from_c_" << id << "(const " << c
			  << " &in, xport::ResultStorage &) {\n\tsize_t i = 0;\n\treturn xport::adapt<" << t.cxx
			  << ">::build(xport::accessor_size(in), [&] {\n\t\treturn "
			  << (shared ? "xport::take_pointer<" + item.cxx + ", " : std::string("xport::take_value<"))
			  << cls.cxx << ">(xport::accessor_element<xp_handle>(in, i++), " << info << ")"
			  << ";\n\t});\n}\n"
			  << "\n[[maybe_unused]] static void to_c_" << id << "(const " << t.cxx << " &v, " << c
			  << " &out, xport::ResultStorage &storage) {\n\tout = "
			     "xport::handle_accessor<"
			  << (shared ? "true" : "false") << ">(v, " << info << ", storage);\n}\n";
			return;
		}

		if (t.shape == "view") {
			emit_view(o, id, t);
		} else {
			emit_members(o, id, t);
		}
	}

	// A view is read into storage of its own, which it can then be laid over.
	void emit_view(std::ostringstream &o, int id, const Type &t) const {
		const int element = t.args[0];
		const Type &item = m_.types[static_cast<size_t>(element)];
		const std::string c = plan_.gad_type(id).c_name, element_c = plan_.gad_type(element).c_name;
		const std::string adapter = "xport::adapt<" + t.cxx + ">", storage = "std::vector<" + item.cxx + ">";
		const std::string dtype = "XP_" + upper_identifier(dtype_name(item.dtype));
		o << "\n[[maybe_unused]] static " << storage << "\nfrom_c_" << id << "(const " << c
		  << " &in, [[maybe_unused]] xport::ResultStorage &inputs) {\n"
		  << "\tconst size_t count = xport::array_size(in, " << dtype << ");\n";
		if (t.extent) {
			o << "\txport::check_extent(count, " << *t.extent << ");\n";
		}

		o << "\t" << storage << " result;\n";
		if (item.dtype != Dtype::Bool) {
			o << "\tif (const auto *data = xport::array_data<" << item.cxx << ", " << element_c
			  << ">(in)) {\n\t\tresult.assign(data, data + count);\n\t\treturn result;\n\t}\n";
		}

		o << "\tresult.reserve(count);\n\tfor (size_t i = 0; i < count; ++i) {\n"
		  << "\t\tresult.push_back(" << from_c(element, "xport::array_element<" + element_c + ">(in, i)")
		  << ");\n\t}\n\treturn result;\n}\n";

		o << "\n[[maybe_unused]] static void\nto_c_" << id << "(const " << t.cxx << " &v, " << c
		  << " &out, xport::ResultStorage &strings) {\n"
		  << "\tconst size_t size = " << adapter << "::size(v);\n"
		  << "\tauto *data = strings.allocate<" << element_c << ">(size);\n"
		  << "\tfor (size_t i = 0; i < size; ++i) {\n\t\t" << to_c(element, adapter + "::data(v)[i]", "data[i]")
		  << "\n\t}\n\tout = xport::collection_array(data, size, " << dtype << ", strings);\n}\n";
	}

	// A sequence, set or map is converted by what its adapter provides, whatever the type is called.
	void emit_members(std::ostringstream &o, int id, const Type &t) const {
		const int element = t.args[0];
		const Type &item = m_.types[static_cast<size_t>(element)];
		const std::string c = plan_.gad_type(id).c_name, element_c = plan_.gad_type(element).c_name;
		const std::string adapter = "xport::adapt<" + t.cxx + ">";
		const bool accessor = t.kind == Kind::Accessor, map = t.shape == "map";
		const std::string dtype =
		    item.kind == Kind::Scalar ? "XP_" + upper_identifier(dtype_name(item.dtype)) : "XP_RECORD";

		o << "\n[[maybe_unused]] static " << t.cxx << "\nfrom_c_" << id << "(const " << c
		  << " &in, [[maybe_unused]] xport::ResultStorage &inputs) {\n"
		  << "\tconst size_t count = "
		  << (accessor ? "xport::accessor_size(in)" : "xport::array_size(in, " + dtype + ")") << ";\n";
		if (t.extent) {
			o << "\txport::check_extent(count, " << *t.extent << ");\n";
		}

		if (!accessor && item.kind == Kind::Scalar && item.dtype != Dtype::Bool) {
			o << "\tif (const auto *data = xport::array_data<" << item.cxx << ", " << element_c
			  << ">(in)) {\n\t\t" << t.cxx << " result {};\n"
			  << "\t\tif (xport::copy_in(result, data, count)) {\n\t\t\treturn result;\n\t\t}\n\t}\n";
		}

		const std::string read =
		    (accessor ? "xport::accessor_element<" : "xport::array_element<") + element_c + ">(in, i)";
		o << "\tsize_t i = 0;\n\t" << t.cxx << " result = " << adapter << "::build(count, [&] {\n"
		  << "\t\tauto item = " << from_c(element, read) << ";\n"
		  << "\t\t++i;\n\t\treturn item;\n\t});\n";
		if (t.shape == "set" || t.shape == "map") {
			o << "\tif (" << adapter << "::size(result) != count) {\n"
			  << "\t\tthrow xport::Failure { XP_ERR_INVALID_ARGUMENT, \"duplicate collection key\" "
			     "};\n\t}\n";
		}

		o << "\treturn result;\n}\n";

		// A sequence the shim is the last to use is handed over whole. R and Julia may then write into it.
		if (t.contiguous) {
			o << "\n[[maybe_unused]] static void\nto_c_" << id << "(" << t.cxx << " &&v, " << c
			  << " &out, xport::ResultStorage &strings) {\n"
			  << "\tauto &held = strings.hold(std::move(v));\n"
			  << "\tout = xport::collection_array(const_cast<" << item.cxx << " *>(" << adapter
			  << "::data(held)), " << adapter << "::size(held), " << dtype << ", strings);\n"
			  << "\tout.flags &= ~static_cast<uint32_t>(XP_ARRAY_READONLY);\n}\n";
		}

		o << "\n[[maybe_unused]] static void\nto_c_" << id << "(const " << t.cxx << " &v, " << c
		  << " &out, xport::ResultStorage &strings) {\n"
		  << "\tconst size_t size = " << adapter << "::size(v);\n"
		  << "\tauto *data = strings.allocate<" << element_c << ">(size);\n";
		const bool bulk = !accessor && item.kind == Kind::Scalar && item.dtype == Dtype::F64;
		if (bulk) {
			o << "\tif (!xport::copy_out(v, data)) {\n";
		}

		o << "\tsize_t i = 0;\n\t" << adapter;
		if (map) {
			o << "::read(v, [&](const auto &key, const auto &mapped) {\n"
			  << "\t\tconst " << item.cxx << " entry(key, mapped);\n\t\t"
			  << to_c(element, "entry", "data[i]");
		} else {
			o << "::read(v, [&](const auto &item) {\n\t\t" << to_c(element, "item", "data[i]");
		}

		o << "\n\t\t++i;\n\t});\n";
		if (bulk) {
			o << "\t}\n";
		}

		o << "\tout = "
		  << (accessor ? "xport::collection_accessor(data, size, strings)"
			       : "xport::collection_array(data, size, " + dtype + ", strings)")
		  << ";\n}\n";
	}

	void emit_one(std::ostringstream &o, int id) const {
		const Type &t = m_.types[static_cast<size_t>(id)];
		if (t.kind == Kind::Array || t.kind == Kind::Accessor) {
			emit_collection(o, id, t);
			return;
		}

		if (t.kind == Kind::Pointer) {
			emit_pointer(o, id, t);
			return;
		}

		const std::string c = plan_.gad_type(id).c_name;
		const std::string n = std::to_string(id), adapter = "xport::adapt<" + t.cxx + ">";
		o << "\n[[maybe_unused]] static " << t.cxx << "\nfrom_c_" << n << "([[maybe_unused]] const " << c
		  << " &in, [[maybe_unused]] xport::ResultStorage &inputs) {\n";
		switch (t.kind) {
		case Kind::Struct: {
			const StructDecl &s = m_.structs[static_cast<size_t>(t.decl)];
			std::vector<std::string> values;
			for (const Field &f : s.fields) {
				values.push_back(from_c(f.type, "in." + f.name));
			}

			o << "\treturn " << t.cxx << " { " << join(values, ", ") << " };\n";
			break;
		}
		case Kind::Optional: {
			const auto &inner = m_.types[static_cast<size_t>(t.args[0])];
			if (t.container == "shared_handle") {
				o << "\treturn in.has_value != 0 ? xport::take_pointer<" << t.cxx << ", " << inner.cxx
				  << ">(in.value.value, &" << plan_.type_symbols[static_cast<size_t>(inner.decl)]
				  << ") : " << t.cxx << "();\n";
			} else if (t.container == "shared_const_collection") {
				o << "\treturn in.has_value != 0 ? xport::from_shared<" << t.cxx
				  << ">(std::make_shared<const " << inner.cxx << ">(" << from_c(t.args[0], "in.value")
				  << ")) : " << t.cxx << "();\n";
			} else {
				o << "\treturn in.has_value != 0 ? " << adapter << "::some("
				  << from_c(t.args[0], "in.value") << ") : " << adapter << "::none();\n";
			}

			break;
		}
		case Kind::Variant:
			o << "\tswitch (in.index) {\n";
			for (size_t a = 0; a < t.args.size(); a++) {
				o << "\tcase " << a << ":\n\t\treturn " << adapter << "::build<" << a << ">("
				  << from_c(t.args[a], "in.value.v" + std::to_string(a)) << ");\n";
			}

			o << "\tdefault:\n\t\tthrow xport::Failure { XP_ERR_INVALID_ARGUMENT, "
			     "\"variant index out of range\" };\n\t}\n";
			break;
		case Kind::Tuple: {
			std::vector<std::string> values;
			for (size_t a = 0; a < t.args.size(); a++) {
				values.push_back(from_c(t.args[a], "in.e" + std::to_string(a)));
			}

			o << "\treturn " << adapter << "::build(" << join(values, ", ") << ");\n";
			break;
		}
		default:
			break;
		}

		o << "}\n\n[[maybe_unused]] static void\nto_c_" << n << "([[maybe_unused]] " << t.cxx << " const &v, "
		  << c << " &out, [[maybe_unused]] xport::ResultStorage &strings) {\n";
		o << "\tout = " << c << " {};\n";
		switch (t.kind) {
		case Kind::Struct: {
			const StructDecl &s = m_.structs[static_cast<size_t>(t.decl)];
			for (const Field &f : s.fields) {
				o << "\t" << to_c(f.type, "v." + f.name, "out." + f.name) << "\n";
			}

			break;
		}
		case Kind::Optional: {
			const bool shared = t.container == "shared_handle" || t.container == "shared_const_collection";
			const std::string has = shared ? adapter + "::get(v) != nullptr" : adapter + "::has(v)";
			o << "\tout.has_value = " << has << " ? 1 : 0;\n\tif (" << has << ") {\n\t\t";
			if (t.container == "shared_handle") {
				const auto &inner = m_.types[static_cast<size_t>(t.args[0])];
				o << "out.value = xport::own_callback_result<true>(xport::to_shared(v), &"
				  << plan_.type_symbols[static_cast<size_t>(inner.decl)] << ", strings);";
			} else {
				o << to_c(t.args[0], shared ? "*" + adapter + "::get(v)" : adapter + "::get(v)",
					  "out.value");
			}

			o << "\n\t}\n";
			break;
		}
		case Kind::Variant:
			o << "\tswitch (" << adapter << "::index(v)) {\n";
			for (size_t a = 0; a < t.args.size(); a++) {
				o << "\tcase " << a << ":\n\t\tout.index = " << a << ";\n\t\t"
				  << to_c(t.args[a], adapter + "::get<" + std::to_string(a) + ">(v)",
					  "out.value.v" + std::to_string(a))
				  << "\n\t\tbreak;\n";
			}

			o << "\tdefault:\n\t\tthrow xport::Failure { XP_ERR_INVALID_ARGUMENT, "
			     "\"the variant holds no value\" };\n\t}\n";
			break;
		case Kind::Tuple:
			for (size_t a = 0; a < t.args.size(); a++) {
				o << "\t"
				  << to_c(t.args[a], adapter + "::get<" + std::to_string(a) + ">(v)",
					  "out.e" + std::to_string(a))
				  << "\n";
			}

			break;
		default:
			break;
		}

		o << "}\n";
	}
};

const char *mode_name(ExceptionNames mode) {
	switch (mode) {
	case ExceptionNames::Hardcoded:
		return "Hardcoded";
	case ExceptionNames::PreferHardcoded:
		return "PreferHardcoded";
	case ExceptionNames::PreferRtti:
		return "PreferRtti";
	case ExceptionNames::Rtti:
		return "Rtti";
	}

	return "PreferHardcoded";
}

std::string cpp_string(std::string_view text) {
	std::string out = "\"";
	for (unsigned char c : text) {
		if (c >= 32 && c < 127 && c != '"' && c != '\\') {
			out += static_cast<char>(c);
		} else {
			out += '\\';
			out += static_cast<char>('0' + (c >> 6));
			out += static_cast<char>('0' + ((c >> 3) & 7));
			out += static_cast<char>('0' + (c & 7));
		}
	}

	return out + '"';
}

std::string constraint_literal(const Type &type, const std::string &value) {
	switch (type.dtype) {
	case Dtype::Bool:
		return type.kind == Kind::Enum ? value + "LL" : value;
	case Dtype::F32:
	case Dtype::F64:
		return value.find_first_of(".eE") == value.npos ? value + ".0" : value;
	case Dtype::U8:
	case Dtype::U16:
	case Dtype::U32:
	case Dtype::U64:
		return value + "ULL";
	default:
		return value == "-9223372036854775808" ? "(-9223372036854775807LL - 1)" : value + "LL";
	}
}

// One recorder per ABI type, and the shape of each callback type, for xport_trace.hpp.
void emit_recorders(std::ostringstream &o, const Plan &plan) {
	const auto name = [](int id) { return "xt_value_" + std::to_string(id); };
	for (size_t i = 0; i < plan.types.size(); i++) {
		const GadType &t = plan.types[i];
		if (t.kind == Kind::Unit) {
			continue;
		}

		const int id = static_cast<int>(i);
		const auto arg = [&](size_t a) -> const GadType & {
			return plan.types[static_cast<size_t>(t.args[a])];
		};
		std::ostringstream body;
		const std::string writer = "f.recorder.writer.";
		const std::string record_optional = "\t" + writer + "count(v.has_value != 0 ? 1 : 0);\n";
		switch (t.kind) {
		case Kind::Scalar:
			if (t.dtype == Dtype::Bool) {
				body << "\t" << writer << "boolean(v != 0);\n";
			} else if (t.dtype == Dtype::F32 || t.dtype == Dtype::F64) {
				body << "\t" << writer << "floating(v);\n";
			} else if (c_type(t.dtype).starts_with('u')) {
				body << "\t" << writer << "unsigned_integer(v);\n";
			} else {
				body << "\t" << writer << "integer(v);\n";
			}

			break;
		case Kind::Enum:
			body << "\t" << writer << "integer(v);\n";
			break;
		case Kind::String:
			body << "\tf.string(v);\n";
			break;
		case Kind::Class:
			if (t.c_name == "xp_callback_borrowed") {
				body << "\tf.callback_handle(v.handle);\n\t" << writer << "count(v.parent);\n";
			} else if (t.c_name == "xp_handle") {
				body << "\tf.handle(v);\n";
			} else {
				body << "\tf.callback_handle(v);\n";
			}

			break;
		case Kind::Struct:
			for (const auto &[field, type] : t.fields) {
				body << "\t" << name(type) << "(f, &v." << field << ");\n";
			}

			break;
		case Kind::Optional:
			body << record_optional << "\tif (v.has_value != 0) {\n\t\t" << name(t.args[0])
			     << "(f, &v.value);\n\t}\n";
			break;
		case Kind::Pointer:
			if (t.c_name == "xp_callback_inout") {
				body << "\tf.inout(v, " << name(t.args[0]) << ");\n";
				break;
			}

			if (t.indirection.extent == ExtentKind::One) {
				body << record_optional << "\tif (v.has_value != 0) {\n\t\t" << name(t.args[0])
				     << "(f, &v.value);\n\t}\n";
				break;
			}

			[[fallthrough]];
		case Kind::Array:
			if (arg(0).kind == Kind::Scalar) {
				body << "\tf.array(v, XP_" << upper_identifier(dtype_name(arg(0).dtype)) << ", sizeof("
				     << arg(0).c_name << "));\n";
			} else {
				body << "\tf.records(v, sizeof(" << arg(0).c_name << "), " << name(t.args[0]) << ");\n";
			}

			break;
		case Kind::Accessor:
			body << "\tf.accessor(v, " << name(t.args[0]) << ");\n";
			break;
		case Kind::Variant:
			body << "\t" << writer << "variant(v.index);\n\tswitch (v.index) {\n";
			for (size_t a = 0; a < t.args.size(); a++) {
				body << "\tcase " << a << ":\n\t\t" << name(t.args[a]) << "(f, &v.value.v" << a
				     << ");\n\t\tbreak;\n";
			}

			body << "\t}\n";
			break;
		case Kind::Tuple:
			for (size_t a = 0; a < t.args.size(); a++) {
				body << "\t" << name(t.args[a]) << "(f, &v.e" << a << ");\n";
			}

			break;
		case Kind::Callback: {
			const size_t arity = t.args.size() - 1;
			o << "\n[[maybe_unused]] static void xt_args_" << id
			  << "([[maybe_unused]] xport::trace::Frame &f, [[maybe_unused]] const void **args) {\n";
			for (size_t a = 0; a < arity; a++) {
				o << "\t{\n\t\tauto *value = f.copy<" << arg(a + 1).c_name << ">(args[" << a
				  << "]);\n\t\t" << name(t.args[a + 1]) << "(f, value);\n\t\targs[" << a
				  << "] = value;\n\t}\n";
			}

			const bool returns = arg(0).kind != Kind::Unit;
			if (returns) {
				o << "}\n\nstatic void xt_result_" << id
				  << "(xport::trace::Frame &f, const void **result) {\n\tauto *value = f.copy<"
				  << arg(0).c_name << ">(*result);\n\t" << name(t.args[0])
				  << "(f, value);\n\t*result = value;\n";
			}

			o << "}\n\nstatic const xport::trace::CallbackShape xt_shape_" << id << "{ " << arity
			  << ", xt_args_" << id << ", " << (returns ? "xt_result_" + std::to_string(id) : "nullptr")
			  << " };\n";
			body << "\tf.callback(v, xt_shape_" << id << ");\n";
			break;
		}
		case Kind::Unit:
			break;
		}

		o << "\n[[maybe_unused]] static void " << name(id)
		  << "([[maybe_unused]] xport::trace::Frame &f, void *value) {\n\t[[maybe_unused]] auto &v = "
		     "*static_cast<"
		  << t.c_name << " *>(value);\n"
		  << body.str() << "}\n";
	}
}

std::string record_arguments(const Plan &plan, size_t index) {
	const Function &f = plan.model().functions[index];
	const auto record = [&](int type, const std::string &pointer) {
		return "\t\txt_value_" + std::to_string(plan.gad_of[static_cast<size_t>(type)]) + "(xt_call.frame(), " +
		       pointer + ");\n";
	};

	std::string out = "#ifdef XT_TRACE\n\txport::trace::Call xt_call(xt_recorder(), \"" + plan.symbols[index] +
			  "\");\n\tif (xt_call) {\n";
	if (is_member(f)) {
		out += "\t\txt_call.frame().handle(self);\n";
	}

	for (size_t i = 0; i < f.params.size(); i++) {
		if (takes_input(f.params[i])) {
			out += record(f.params[i].use.type, "&a" + std::to_string(i));
		}
	}

	return out + "\t\txt_call.entered();\n\t}\n#endif\n";
}

std::string record_results(const Plan &plan, size_t index) {
	const Function &f = plan.model().functions[index];
	const Shape shape{plan, plan.model(), f};
	const auto record = [&](int type, const std::string &pointer) {
		return "\t\txt_value_" + std::to_string(plan.gad_of[static_cast<size_t>(type)]) + "(xt_call.frame(), " +
		       pointer + ");\n";
	};

	std::string out = "#ifdef XT_TRACE\n\tif (xt_call && xt_call.returned(status, *err)) {\n";
	if (shape.has_result()) {
		out += record(f.ret.type, "out");
	}

	for (size_t i = 0; i < f.params.size(); i++) {
		if (gives_output(f.params[i])) {
			out += record(f.params[i].use.type, "out" + std::to_string(i));
		}
	}

	if (shape.has_box()) {
		out += "\t\txt_call.attach(release);\n";
	}

	return out + "\t}\n#endif\n";
}

class FunctionBody {
	const Plan &plan_;
	const Extraction &m_;
	const Function &f_;
	const Convert &convert_;
	const Shape shape_;
	std::ostringstream body_;

	std::string class_cxx(int owner) const { return m_.classes[static_cast<size_t>(owner)].cxx; }

	std::string type_info_of(int class_type) const {
		return "&" + plan_.type_symbols[static_cast<size_t>(m_.types[static_cast<size_t>(class_type)].decl)];
	}

	bool is_parent_parameter(size_t i) const {
		return f_.ret.access.own == Own::Borrowed && f_.ret.access.parent == ParentKind::Param &&
		       f_.ret.access.parent_param == static_cast<int>(i) + is_member(f_);
	}

	std::string argument(size_t i) {
		const Parameter &p = f_.params[i];
		const Type &t = m_.types[static_cast<size_t>(p.use.type)];
		const std::string a = "a" + std::to_string(i), v = "p" + std::to_string(i);
		if (t.kind == Kind::Class) {
			const std::string cls = t.cxx;
			const std::string info = type_info_of(p.use.type);
			const std::string track = is_parent_parameter(i) ? ", true" : "";
			const std::string access = p.use.access.writable ? ", true" : ", false";
			if (!p.use.access.nullable) {
				line("if (!" + a + ".ptr) throw xport::Failure { XP_ERR_NULL_DEREF, " +
				     "\"is null or has been released\", " + cpp_string(p.name) + " };");
			}

			switch (p.use.form) {
			case Form::Value:
				line("auto " + v + " = xport::take_value<" + cls + ">(" + a + ", " + info + ");");
				return "std::move_if_noexcept(" + v + ")";
			case Form::ConstLRef:
			case Form::LRef:
				line("auto " + v + " = xp_pin<" + cls + ">(" + a + ", " + info +
				     (is_parent_parameter(i)  ? access + track + ");"
				      : p.use.access.writable ? ");"
							      : ", false);"));
				keep_alive(p, v);
				return p.use.access.writable ? "*" + v : "std::as_const(*" + v + ")";
			case Form::ConstPointer:
			case Form::Pointer:
				line("auto " + v + (p.use.access.nullable ? " = xp_pin_nullable<" : " = xp_pin<") +
				     cls + ">(" + a + ", " + info +
				     (is_parent_parameter(i)  ? access + track + ");"
				      : p.use.access.writable ? ");"
							      : ", false);"));
				keep_alive(p, v);
				return p.use.access.writable ? v + ".ptr"
							     : "static_cast<const " + cls + " *>(" + v + ".ptr)";
			case Form::UniquePtr:
				line("auto " + v + " = " +
				     held("from_unique", p.use,
					  "xport::take_unique<" + cls + ">(" + a + ", " + info + ")") +
				     ";");
				return "std::move(" + v + ")";
			case Form::SharedPtr:
				line("auto " + v + " = xport::take_pointer<" + p.use.holder + ", " + cls + ">(" + a +
				     ", " + info + ");");
				return v;
			case Form::WeakPtr:
				line("auto " + v + " = xport::take_weak<" + p.use.holder + ", " + cls + ">(" + a +
				     ", " + info + ");");
				return v;
			}
		}

		if (p.dir != Dir::In) { // declared with the outputs
			const std::string out = "o" + std::to_string(i);
			return is_pointer(p.use.form) ? "(" + out + " ? std::addressof(*" + out + ") : nullptr)" : out;
		}

		if (t.shape == "view") {
			const std::string adapter = "xport::adapt<" + t.cxx + ">";
			if (p.use.layout == Layout::Copy) {
				line("auto " + v + " = " + convert_.from_c(p.use.type, a) + ";");
				return adapter + "::over(" + v + ".data(), " + v + ".size())";
			}

			const Type &item = m_.types[static_cast<size_t>(t.args[0])];
			const auto dtype = "XP_" + upper_identifier(dtype_name(item.dtype));
			line("const size_t count" + v + " = xport::array_size(" + a + ", " + dtype + ");");
			if (t.extent) {
				line("xport::check_extent(count" + v + ", " + std::to_string(*t.extent) + ");");
			}

			line("std::vector<" + item.cxx + "> " + v + ";");
			line("auto *data" + v + " = xport::array_data<" + item.cxx + ", " + c_type(item.dtype) + ">(" +
			     a + ");");
			line("if (data" + v + " == nullptr && count" + v + " != 0) {");
			line("\t" + v + " = " + convert_.from_c(p.use.type, a) + ";");
			line("\tdata" + v + " = " + v + ".data();");
			line("}");
			return adapter + "::over(data" + v + ", count" + v + ")";
		}

		line("auto " + v + " = " + convert_.from_c(p.use.type, a) + ";");
		if (t.shape == "function_view") {
			return "xport::lend<" + t.cxx + ">(" + v + ")";
		}

		if (is_pointer(p.use.form)) {
			return "(" + v + " ? std::addressof(std::as_const(*" + v + ")) : nullptr)";
		}

		if (p.use.form == Form::ConstLRef) {
			return "std::as_const(" + v + ")";
		}

		return p.use.form == Form::Value ? "std::move(" + v + ")" : v;
	}

	// What was taken from a handle, as the smart pointer the library declares.
	static std::string held(const char *conversion, const TypeUse &use, const std::string &taken) {
		return use.holder.empty() ? taken
					  : std::string("xport::") + conversion + "<" + use.holder + ">(" + taken + ")";
	}

	void line(const std::string &text) { body_ << "\t\t" << text << "\n"; }

	void check_constraints(const TypeUse &use, const std::string &value, const std::string &subject,
			       bool is_result) {
		if (use.constraints.empty()) {
			return;
		}

		const Type &type = m_.types[static_cast<size_t>(use.type)];
		auto size = [&]() -> std::string {
			switch (type.kind) {
			case Kind::String:
				return value + ".len";
			case Kind::Accessor:
				return "xport::accessor_size(" + value + ")";
			default: {
				const Type &element = m_.types[static_cast<size_t>(type.args[0])];
				const std::string dtype = element.kind == Kind::Scalar
							      ? "XP_" + upper_identifier(dtype_name(element.dtype))
							      : "XP_RECORD";
				return "xport::array_size(" + value + ", " + dtype + ")";
			}
			}
		};

		for (const Constraint &c : use.constraints) {
			std::string test;
			bool use_size = false;
			switch (c.kind) {
			case ConstraintKind::Min:
			case ConstraintKind::Max:
				test = value + (c.kind == ConstraintKind::Min ? " >= " : " <= ") +
				       constraint_literal(type, c.values[0]);
				break;
			case ConstraintKind::OneOf: {
				std::vector<std::string> alternatives;
				for (const auto &v : c.values) {
					const std::string expected = type.kind == Kind::String
									 ? "std::string_view(" + cpp_string(v) + ", " +
									       std::to_string(v.size()) + ")"
									 : constraint_literal(type, v);
					alternatives.push_back(
					    (type.kind == Kind::String ? "xport::view_of(" + value + ")" : value) +
					    " == " + expected);
				}

				test = join(alternatives, " || ");
				break;
			}
			case ConstraintKind::NonEmpty:
				test = size() + " != 0";
				break;
			case ConstraintKind::Length:
				use_size = true;
				if (c.values[0] == c.values[1]) {
					test = "length == " + c.values[0] + "ULL";
				} else {
					test = (c.values[0] == "0" ? "" : "length >= " + c.values[0] + "ULL && ") +
					       "length <= " + c.values[1] + "ULL";
				}

				break;
			case ConstraintKind::Finite:
				test = "std::isfinite(" + value + ")";
				break;
			case ConstraintKind::NonNull:
				test = value + (type.kind == Kind::Optional ? ".has_value != 0" : ".fn != nullptr");
				break;
			}

			if (use_size) {
				line("{");
				line("\tconst size_t length = " + size() + ";");
			}

			line(std::string(use_size ? "\t" : "") + "if (XP_CHECK_CONTRACT_CONSTRAINTS && !(" + test +
			     ")) throw xport::Failure { " +
			     std::string(is_result ? "XP_ERR_RESULT_CONSTRAINT" : "XP_ERR_CONSTRAINT") + ", " +
			     cpp_string("violates " + c.reason) + ", " + cpp_string(subject) + " };");
			if (use_size) {
				line("}");
			}
		}
	}

	void keep_alive(const Parameter &p, const std::string &pin) {
		if (p.use.lifetime == Lifetime::Object) {
			line("pins_object.push_back(" + pin + ".keep_alive());");
		} else if (p.use.lifetime == Lifetime::Program) {
			line("pins_program.push_back(" + pin + ".keep_alive());");
		}
	}

	bool pins_in_object() const {
		return std::ranges::any_of(f_.params,
					   [](const Parameter &p) { return p.use.lifetime == Lifetime::Object; });
	}

	bool pins_forever() const {
		return std::ranges::any_of(f_.params,
					   [](const Parameter &p) { return p.use.lifetime == Lifetime::Program; });
	}

	std::string call(const std::vector<std::string> &args) const {
		const std::string joined = join(args, ", ");
		const std::string &native = f_.native_name.empty() ? f_.name : f_.native_name;
		switch (f_.kind) {
		case FunctionKind::Free: {
			std::string name = "::";
			if (!f_.native_owner.empty()) {
				name = f_.native_owner + "::";
			} else {
				for (const std::string &s : f_.scope) {
					name += s + "::";
				}
			}

			if (f_.pointer_type.empty()) {
				return name + native + "(" + joined + ")";
			}

			return "(static_cast<" + f_.pointer_type + ">(&" + name + native + "))(" + joined + ")";
		}
		case FunctionKind::Ctor:
			if (f_.override_constructor) {
				const auto &owner = m_.classes[static_cast<size_t>(f_.owner)];
				const auto split = args.end() - static_cast<ptrdiff_t>(owner.overrides.size());
				std::vector<std::string> reordered(split, args.end());
				reordered.insert(reordered.end(), args.begin(), split);
				return "std::unique_ptr<" + owner.cxx + ">(std::make_unique<xp_override_" +
				       std::to_string(f_.owner) + ">(" + join(reordered, ", ") + "))";
			}

			return "xport::construct<" + class_cxx(f_.owner) + ">(" + joined + ")";
		case FunctionKind::Method:
			if (!f_.helper.empty()) {
				return f_.helper + "(*me" + (args.empty() ? "" : ", " + joined) + ")";
			}

			return "((*me).*static_cast<" + f_.pointer_type + ">(&" + class_cxx(f_.owner) + "::" + native +
			       "))(" + joined + ")";
		case FunctionKind::Getter:
			return "me->" + f_.name;
		case FunctionKind::Setter:
			return "me->" + f_.name + " = " + args[0];
		}

		return "";
	}

public:
	FunctionBody(const Plan &plan, const Convert &convert, const Function &f)
	    : plan_(plan), m_(plan.model()), f_(f), convert_(convert), shape_{plan, plan.model(), f} {}

	std::string text() {
		line("[[maybe_unused]] xport::ResultStorage inputs;");
		if (pins_in_object()) {
			line("std::vector<xport::PinToken> pins_object;");
		}

		if (pins_forever()) {
			line("std::vector<xport::PinToken> pins_program;");
		}

		for (size_t i = 0; i < f_.params.size(); ++i) {
			const Parameter &p = f_.params[i];
			if (takes_input(p)) {
				check_constraints(p.use, "a" + std::to_string(i), p.name, false);
			}
		}

		if (is_member(f_)) {
			const std::string cls = class_cxx(f_.owner);
			const bool track = (shape_.kind_of(f_.ret.type) == Kind::Class ||
					    m_.types[static_cast<size_t>(f_.ret.type)].borrowed_vector) &&
					   f_.ret.access.own == Own::Borrowed &&
					   f_.ret.access.parent == ParentKind::Self;
			line("auto me = xp_pin<" + cls + ">(self, &" +
			     plan_.type_symbols[static_cast<size_t>(f_.owner)] +
			     (receiver_of(f_).access.writable ? ", true" : ", false") + (track ? ", true);" : ");"));
			if ((retains_in_object() || pins_in_object()) && f_.kind == FunctionKind::Method) {
				// Checked before the call: afterwards the provider may already hold
				// the pointers.
				line("if (me.retained == nullptr) {");
				line("\tthrow xport::Failure { XP_ERR_UNSUPPORTED, \"retained "
				     "pointers "
				     "need a receiver handle that "
				     "owns its object\" };");
				line("}");
			}
		}

		std::vector<std::string> args;
		for (size_t i = 0; i < f_.params.size(); i++) {
			args.push_back(argument(i));
		}

		const bool box = shape_.has_box();
		for (size_t i = 0; i < f_.params.size(); i++) {
			const Type &t = m_.types[static_cast<size_t>(f_.params[i].use.type)];
			if (t.kind == Kind::Pointer && t.indirection.extent == ExtentKind::FromParam &&
			    takes_input(f_.params[i])) {
				line("xport::check_covers(xport::array_size(a" + std::to_string(i) + ", " +
				     dtype_of(t) + "), a" + std::to_string(t.indirection.param) + ");");
			}
		}

		// Output values are local. The box keeps composite payloads alive for the
		// caller.
		for (size_t i = 0; i < f_.params.size(); i++) {
			const Parameter &p = f_.params[i];
			if (!gives_output(p)) {
				continue;
			}

			const Type &t = m_.types[static_cast<size_t>(p.use.type)];
			if (t.kind == Kind::Pointer) {
				const std::string index = std::to_string(i);
				const Type &item = m_.types[static_cast<size_t>(t.args[0])];
				if (p.dir == Dir::Out) {
					line(t.cxx + " o" + index + " = inputs.allocate<" + item.cxx + ">(1);");
				} else {
					line(t.cxx + " o" + index + " = " + convert_.from_c(p.use.type, "a" + index) +
					     ";");
					if (t.indirection.extent != ExtentKind::One) {
						line("const size_t n" + index + " = xport::array_size(a" + index +
						     ", " + dtype_of(t) + ");");
					}
				}

				continue;
			}

			if (t.shape == "view") {
				const auto index = std::to_string(i);
				line("auto storage" + index + " = " + convert_.from_c(p.use.type, "a" + index) + ";");
				line(t.cxx + " o" + index + " = xport::adapt<" + t.cxx + ">::over(storage" + index +
				     ".data(), storage" + index + ".size());");
				continue;
			}

			const std::string init =
			    p.dir == Dir::InOut ? convert_.from_c(p.use.type, "a" + std::to_string(i)) : t.cxx + " {}";
			line(t.cxx + " o" + std::to_string(i) + " = " + init + ";");
		}

		if (box) {
			line("*release = xp_release { nullptr, nullptr };");
			line("auto box = std::make_unique<xport::ResultStorage>();");
			line("[[maybe_unused]] auto &strings = *box;");
		}

		if (f_.override_constructor) {
			const auto &callbacks = m_.classes[static_cast<size_t>(f_.owner)].overrides;
			const size_t first = args.size() - callbacks.size();
			for (size_t i = 0; i < callbacks.size(); i++) {
				if (callbacks[i].pure) {
					line("if (!a" + std::to_string(first + i) + ".fn) {");
					line("\tthrow xport::Failure { XP_ERR_INVALID_ARGUMENT, "
					     "\"missing "
					     "override for " +
					     callbacks[i].name + "\" };");
					line("}");
				}
			}
		}

		const std::string expression = call(args);
		const auto result_kind = shape_.kind_of(f_.ret.type);
		const bool deferred_result = result_kind == Kind::Class || result_kind == Kind::Callback;
		if (deferred_result) {
			line("decltype(auto) result = (" + expression + ");");
		} else {
			emit_call(expression);
			check_constraints(f_.ret, "(*out)", "result", true);
		}

		for (size_t i = 0; i < f_.params.size(); i++) {
			const Parameter &p = f_.params[i];
			if (gives_output(p)) {
				const std::string index = std::to_string(i);
				const Type &t = m_.types[static_cast<size_t>(p.use.type)];
				if (t.kind == Kind::Pointer && t.indirection.extent != ExtentKind::One) {
					// A buffer comes back with the length it went in with.
					line("to_c_" + std::to_string(p.use.type) + "_n(o" + index + ", n" + index +
					     ", *out" + index + ", strings);");
					continue;
				}

				// A vector is moved into the result's storage rather than copied.
				line(convert_.to_c(p.use.type, "std::move(o" + index + ")", "*out" + index));
				check_constraints(p.use, "(*out" + index + ")", p.name, true);
			}
		}

		if (deferred_result) {
			const auto &use = f_.ret;
			if (result_kind == Kind::Class && !use.access.nullable &&
			    (is_pointer(use.form) || use.form == Form::UniquePtr || use.form == Form::SharedPtr)) {
				line("if (!result) throw xport::Failure { XP_ERR_NULL_DEREF, "
				     "\"provider returned a null handle\" };");
			}

			emit_call("std::forward<decltype(result)>(result)");
			check_constraints(f_.ret, "(*out)", "result", true);
		}

		if (retains_in_object() && f_.kind == FunctionKind::Method) {
			line("me.retained->push_back(std::move(inputs));");
		}

		if (pins_in_object() && f_.kind == FunctionKind::Method) {
			line("for (auto &token : pins_object) {");
			line("\tme.pinned->push_back(std::move(token));");
			line("}");
		}

		if (pins_forever()) {
			line("xport::retain_forever(std::move(pins_program));");
		}

		if (box) {
			line("*release = xport::release_of(std::move(box));");
		}

		return body_.str();
	}

private:
	static std::string dtype_of_scalar(const Type &item) {
		return item.kind == Kind::Scalar ? "XP_" + upper_identifier(dtype_name(item.dtype)) : "XP_RECORD";
	}

	std::string dtype_of(const Type &pointer) const {
		return dtype_of_scalar(m_.types[static_cast<size_t>(pointer.args[0])]);
	}

	bool holds_object_storage(int type) const {
		const Type &t = m_.types[static_cast<size_t>(type)];
		if (t.kind == Kind::Callback) {
			return false;
		}

		return (t.kind == Kind::Pointer && t.indirection.lifetime == Lifetime::Object) ||
		       std::ranges::any_of(t.args, [&](int a) { return holds_object_storage(a); });
	}

	bool retains_in_object() const {
		return std::ranges::any_of(f_.params,
					   [&](const Parameter &p) { return holds_object_storage(p.use.type); });
	}

	void emit_call(const std::string &expression) {
		const Type &r = m_.types[static_cast<size_t>(f_.ret.type)];
		if (r.kind == Kind::Unit) {
			line(expression + ";");
			return;
		}

		if (lends_memory(m_, f_)) {
			const Type &item = m_.types[static_cast<size_t>(r.args[0])];
			line("auto &lent = " + expression + ";");
			// Releasing the handle leaves the object alive while the result is.
			line("strings.hold(me.keep_alive());");
			const std::string adapter = "xport::adapt<" + r.cxx + ">";
			const std::string data = adapter + "::data(lent)";
			const std::string size = adapter + "::size(lent)";
			line("*out = xport::collection_array(const_cast<" + item.cxx + " *>(" + data + "), " + size +
			     ", XP_" + upper_identifier(dtype_name(item.dtype)) + ", strings);");
			return;
		}

		if (r.borrowed_vector) {
			const auto &item = m_.types[static_cast<size_t>(r.args[0])];
			const std::string accessor = item.container == "shared_ptr" ? "xport::handle_accessor<true>"
										    : "xport::borrowed_accessor";
			line("*out = " + accessor + "(" + expression + ", &" +
			     plan_.type_symbols[static_cast<size_t>(item.decl)] + ", strings, me.source, " +
			     (f_.ret.access.writable ? "me.writable" : "false") + ");");
			return;
		}

		if (r.kind == Kind::Class) {
			const std::string info = type_info_of(f_.ret.type);
			std::string parent_pin;
			if (f_.ret.access.parent == ParentKind::Self) {
				parent_pin = "me";
			} else if (f_.ret.access.parent == ParentKind::Param) {
				parent_pin = "p" + std::to_string(f_.ret.access.parent_param - is_member(f_));
				const std::string check = is_pointer(f_.ret.form) ? " && " + expression : "";
				line("if (!" + parent_pin + ".source" + check +
				     ") throw xport::Failure { "
				     "XP_ERR_INVALID_ARGUMENT, \"borrowed result has no live "
				     "parent\" "
				     "};");
			}

			const std::string parent = parent_pin.empty() ? "{}" : parent_pin + ".source";
			const std::string writable = !f_.ret.access.writable ? "false"
						     : parent_pin.empty()    ? "true"
									     : parent_pin + ".writable";
			const std::string borrow = ", " + info + ", " + parent + ", " + writable + ");";
			switch (f_.ret.form) {
			case Form::Value:
				line("*out = xport::new_value(" + expression + ", " + info + ");");
				break;
			case Form::UniquePtr:
				// A constructor already gives a std::unique_ptr.
				line("*out = xport::new_owned(" +
				     (f_.ret.holder.empty() ? expression : "xport::to_unique(" + expression + ")") +
				     ", " + info + ");");
				if (f_.kind == FunctionKind::Ctor && retains_in_object()) {
					line("xport::retain_in<" + class_cxx(f_.owner) + ">(*out, std::move(inputs));");
				}

				if (f_.kind == FunctionKind::Ctor && pins_in_object()) {
					line("xport::retain_pins_in<" + class_cxx(f_.owner) +
					     ">(*out, std::move(pins_object));");
				}

				break;
			case Form::SharedPtr:
				line("*out = xport::new_shared(xport::to_shared(" + expression + "), " + info + ");");
				break;
			case Form::WeakPtr:
				line("*out = xport::new_weak(" + expression + ", " + info + ");");
				break;
			case Form::LRef:
			case Form::ConstLRef:
				line("*out = xport::new_borrowed(std::addressof(" + expression + ")" + borrow);
				break;
			case Form::Pointer:
			case Form::ConstPointer:
				if (f_.ret.access.own == Own::Owned) {
					line("*out = xport::new_owned(std::unique_ptr<" + r.cxx + ">(" + expression +
					     "), " + info + ");");
				} else {
					line("*out = xport::new_borrowed(" + expression + borrow);
				}

				break;
			}

			return;
		}

		line(convert_.to_c(f_.ret.type, expression, "*out"));
	}
};

void emit_overrides(std::ostringstream &o, const Extraction &model) {
	for (size_t i = 0; i < model.classes.size(); i++) {
		const auto &cls = model.classes[i];
		if (cls.overrides.empty()) {
			continue;
		}

		const std::string name = "xp_override_" + std::to_string(i);
		std::vector<std::string> callbacks, initialize;
		o << "\nclass " << name << " final : public " << cls.cxx << " {\n"
		  << "\tusing Base = " << cls.cxx << ";\n";
		for (size_t j = 0; j < cls.overrides.size(); j++) {
			const auto &type = model.types[static_cast<size_t>(cls.overrides[j].callback_type)];
			const std::string index = std::to_string(j);
			o << "\t" << type.cxx << " callback" << index << "_;\n";
			callbacks.push_back(type.cxx + " callback" + index);
			initialize.push_back("callback" + index + "_(std::move(callback" + index + "))");
		}

		o << "\npublic:\n\ttemplate <class... Args>\n\t" << name << "(" << join(callbacks, ", ")
		  << ", Args &&...args)\n\t    : Base(std::forward<Args>(args)...), " << join(initialize, ", ")
		  << " {}\n";
		for (size_t j = 0; j < cls.overrides.size(); j++) {
			const auto &entry = cls.overrides[j];
			const auto &type = model.types[static_cast<size_t>(entry.callback_type)];
			std::vector<std::string> formals, args;
			for (size_t k = 1; k < type.args.size(); k++) {
				args.push_back("arg" + std::to_string(k));
				formals.push_back(model.types[static_cast<size_t>(type.args[k])].cxx + " " +
						  args.back());
			}

			const std::string callback = "callback" + std::to_string(j) + "_";
			const std::string values = join(args, ", ");
			o << "\n\t" << model.types[static_cast<size_t>(type.args[0])].cxx << " " << entry.name << "("
			  << join(formals, ", ") << ")" << (entry.is_const ? " const" : "")
			  << (entry.lvalue ? " &" : "") << " override {\n\t\tif (" << callback << ") {\n\t\t\treturn "
			  << callback << "(" << values << ");\n\t\t}\n";
			if (entry.pure) {
				o << "\t\tthrow xport::Failure { XP_ERR_INVALID_ARGUMENT, "
				     "\"missing "
				     "override for "
				  << entry.name << "\" };\n";
			} else {
				o << "\t\treturn Base::" << entry.name << "(" << values << ");\n";
			}

			o << "\t}\n";
		}

		o << "};\n";
	}
}

} // namespace

std::string c_type(Dtype d) {
	switch (d) {
	case Dtype::Bool:
		return "uint8_t";
	case Dtype::I8:
		return "int8_t";
	case Dtype::I16:
		return "int16_t";
	case Dtype::I32:
		return "int32_t";
	case Dtype::I64:
		return "int64_t";
	case Dtype::U8:
		return "uint8_t";
	case Dtype::U16:
		return "uint16_t";
	case Dtype::U32:
		return "uint32_t";
	case Dtype::U64:
		return "uint64_t";
	case Dtype::F32:
		return "float";
	case Dtype::F64:
		return "double";
	}

	std::unreachable();
}

std::string layer2_header(const Plan &plan) {
	const std::string &library = plan.options->library;
	const Extraction &m = plan.model();
	const std::string guard = "XP_" + upper_identifier(library) + "_H";
	std::ostringstream o;
	o << "/* Generated by xport (C++ frontend) for " << library << ". Do not edit. Layer 2 of the export shim. */\n"
	  << "#ifndef " << guard << "\n#define " << guard << "\n\n#include \"xport_abi.h\"\n\n"
	  << "#ifdef __cplusplus\nextern \"C\" {\n#endif\n\n";
	for (const GadType &t : plan.types) {
		switch (t.kind) {
		case Kind::Struct:
			o << "typedef struct " << t.c_name << " {\n";
			for (const auto &[name, id] : t.fields) {
				o << "\t" << plan.types[static_cast<size_t>(id)].c_name << " " << name << ";\n";
			}

			o << "} " << t.c_name << ";\n\n";
			break;
		case Kind::Pointer:
			if (t.indirection.extent != ExtentKind::One || t.c_name == "xp_callback_inout") {
				break; // ABI descriptors are predefined
			}

			[[fallthrough]];
		case Kind::Optional:
			o << "typedef struct " << t.c_name << " {\n\tuint8_t has_value;\n\t"
			  << plan.types[static_cast<size_t>(t.args[0])].c_name << " value;\n} " << t.c_name << ";\n\n";
			break;
		case Kind::Variant:
			o << "typedef struct " << t.c_name << " {\n\tuint32_t index;\n\tunion {\n";
			for (size_t a = 0; a < t.args.size(); a++) {
				o << "\t\t" << plan.types[static_cast<size_t>(t.args[a])].c_name << " v" << a << ";\n";
			}

			o << "\t} value;\n} " << t.c_name << ";\n\n";
			break;
		case Kind::Tuple:
			o << "typedef struct " << t.c_name << " {\n";
			for (size_t a = 0; a < t.args.size(); a++) {
				o << "\t" << plan.types[static_cast<size_t>(t.args[a])].c_name << " e" << a << ";\n";
			}

			if (t.args.empty()) {
				o << "\tuint8_t unused;\n";
			}

			o << "} " << t.c_name << ";\n\n";
			break;
		default:
			break;
		}
	}

	for (size_t c = 0; c < m.classes.size(); c++) {
		o << "/* class " << m.classes[c].qualified_name() << " */\nextern const xp_type_info "
		  << plan.type_symbols[c] << ";\n"
		  << release_prototype(plan, c) << ";\n\n";
	}

	for (size_t i = 0; i < m.functions.size(); i++) {
		o << "/* " << signature_comment(plan, m.functions[i]) << " */\n" << prototype(plan, i) << ";\n\n";
	}

	o << "#ifdef __cplusplus\n}\n#endif\n\n#endif /* !" << guard << " */\n";
	return o.str();
}

std::string layer1_source(const Plan &plan) {
	const Options &options = *plan.options;
	const Extraction &m = plan.model();
	const Convert convert(plan);
	std::ostringstream o;
	o << "// Generated by xport (C++ frontend) for " << options.library
	  << ". Do not edit. Layer 1 of the export shim.\n"
	  << "#include <cmath>\n#include <memory>\n#include <optional>\n#include "
	     "<string>\n#include <string_view>\n#include <tuple>\n"
	  << "#include <utility>\n#include <variant>\n\n#include "
	     "\"xport_cxx.hpp\"\n#include \""
	  << export_header_name(options.library) << "\"\n";
	for (const std::string &include : plan.selection->includes) {
		o << "#include \"" << include << "\"\n";
	}

	o << "#ifdef XT_TRACE\n#include \"xport_trace.hpp\"\n\nstatic xport::trace::Recorder *xt_recorder() {\n"
	  << "\treturn xport::trace::recorder(std::string_view(" << cpp_string(plan.gad_hash) << ", "
	  << plan.gad_hash.size() << "), " << cpp_string(options.library) << ");\n}\n#endif\n";

	if (options.exception_names == ExceptionNames::Rtti) {
		o << "\n#if !defined(__cpp_rtti) && !defined(__GXX_RTTI)\n"
		  << "#error \"xport: frontend.cxx.exception_names = rtti needs an export shim "
		     "compiled with RTTI\"\n#endif\n";
	}

	for (size_t c = 0; c < m.classes.size(); c++) {
		const ClassDecl &cls = m.classes[c];
		const std::string bases = plan.type_symbols[c] + "_bases";
		if (!cls.bases.empty()) {
			std::vector<std::string> ids;
			for (int base : cls.bases) {
				ids.push_back(std::to_string(base + 1));
			}

			o << "\nstatic const uint32_t " << bases << "[] = { " << join(ids, ", ") << " };\n";
		}

		o << "\nextern \"C\" const xp_type_info " << plan.type_symbols[c] << " = { \"" << cls.qualified_name()
		  << "\", " << c + 1 << ", " << cls.bases.size() << ", " << (cls.bases.empty() ? "nullptr" : bases)
		  << " };\n";
	}

	o << R"(
template <class T>
static xport::Pin<T>
xp_pin(xp_handle h, const xp_type_info *expected, bool writable = true, bool track = false) {
	[[maybe_unused]] xport::Pin<T> out;
)";
	for (size_t c = 0; c < m.classes.size(); c++) {
		if (!m.classes[c].upcasts.empty()) {
			o << "\tif (xport::try_upcast<T, " << m.classes[c].cxx << ">(h, &" << plan.type_symbols[c]
			  << ", writable, track, out)) {\n\t\treturn out;\n\t}\n";
		}
	}

	o << R"(	return xport::pin<T>(h, expected, writable, track);
}

template <class T>
static xport::Pin<T>
xp_pin_nullable(xp_handle h, const xp_type_info *expected, bool writable = true, bool track = false) {
	return h.ptr == nullptr && (h.type == nullptr || h.type == expected) ? xport::Pin<T>{} : xp_pin<T>(h, expected, writable, track);
}
)";
	convert.emit(o);
	emit_overrides(o, m);
	o << "\n#ifdef XT_TRACE";
	emit_recorders(o, plan);
	o << "#endif\n";
	for (size_t c = 0; c < m.classes.size(); c++) {
		o << "\n// release " << m.classes[c].qualified_name() << "\nextern \"C\" " << release_prototype(plan, c)
		  << " {\n#ifdef XT_TRACE\n\tconst void *object = self.ptr;\n#endif\n"
		  << "\tconst xp_status status = xport::guard<xport::NameSource::" << mode_name(options.exception_names)
		  << ">(err, {}, [&] { xport::release_handle<" << m.classes[c].cxx << ">(self, &"
		  << plan.type_symbols[c] << "); });\n"
		  << "#ifdef XT_TRACE\n\tif (status == XP_OK && xt_recorder() != nullptr) {\n"
		  << "\t\txt_recorder()->release(object);\n\t}\n#endif\n\treturn status;\n}\n";
	}

	for (size_t i = 0; i < m.functions.size(); i++) {
		const Function &f = m.functions[i];
		std::vector<std::string> types, names;
		for (const Thrown &t : f.throws) {
			types.push_back(t.cxx);
			names.push_back("\"" + t.name + "\"");
		}

		o << "\n// " << signature_comment(plan, f) << "\nextern \"C\" " << prototype(plan, i) << " {\n"
		  << record_arguments(plan, i) << "\tconst xp_status status = xport::guard<xport::NameSource::"
		  << (f.status_only ? "Hardcoded" : mode_name(options.exception_names))
		  << (types.empty() ? "" : ", " + join(types, ", ")) << ">(err, {"
		  << (names.empty() ? "" : " " + join(names, ", ") + " ") << "}, [&] {\n"
		  << FunctionBody(plan, convert, f).text() << "\t});\n"
		  << record_results(plan, i) << "\treturn status;\n}\n";
	}

	return o.str();
}

std::vector<TarEntry> export_files(const Plan &plan) {
	return {
	    {export_header_name(plan.options->library), layer2_header(plan)},
	    {"xp_" + plan.options->library + ".cpp", layer1_source(plan)},
	};
}

} // namespace xport
