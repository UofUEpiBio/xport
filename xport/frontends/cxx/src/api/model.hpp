#ifndef XPORT_MODEL_HPP
#define XPORT_MODEL_HPP

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <set>
#include <string>
#include <vector>

namespace xport {

enum class Dtype { Bool, I8, I16, I32, I64, U8, U16, U32, U64, F32, F64 };

enum class Kind {
	Unit,
	Scalar,
	String,
	Enum,
	Struct,
	Class,
	Optional,
	Variant,
	Tuple,
	Array,
	Accessor,
	Callback,
	Pointer
};

enum class ExtentKind { One, Count, FromParam, NulTerminated };
enum class Lifetime { Call, Object, Program };
enum class Aliasing { Unique, Identity };
enum class RepresentationSource { Inferred, Inline, Config };

struct Indirection {
	ExtentKind extent = ExtentKind::One;
	size_t count = 0;	   // Count
	int param = -1;		   // FromParam: index into the native declaration's parameters
	bool has_receiver = false; // The GAD inserts a parameter for the receiver.
	bool nullable = false;
	bool writable = false;
	Lifetime lifetime = Lifetime::Call;
	Aliasing aliasing = Aliasing::Unique;
	RepresentationSource decided_by = RepresentationSource::Inferred;
	std::string why;

	std::string key() const {
		return std::to_string(static_cast<int>(extent)) + ":" + std::to_string(count) + ":" +
		       std::to_string(param) + ":" + (has_receiver ? "m" : "-") + (nullable ? "n" : "-") +
		       (writable ? "w" : "-") + std::to_string(static_cast<int>(lifetime)) +
		       std::to_string(static_cast<int>(aliasing)) + ":" + std::to_string(static_cast<int>(decided_by)) +
		       ":" + why;
	}
};

enum class CallbackHandleForm { Pointer, Reference, Value, Unique, Shared, BorrowedResult };

struct Type {
	Kind kind = Kind::Unit;
	Dtype dtype = Dtype::I32;
	std::string cxx;
	std::string display;
	int decl = -1;
	std::vector<int> args;
	std::vector<std::string> callback_params;
	std::optional<size_t> extent;
	std::string container;
	bool const_element = false;
	std::optional<CallbackHandleForm> callback_handle;
	size_t callback_parent = 0;
	bool value_handle = false;
	bool borrowed_vector = false;
	bool callback_inout = false;
	bool pair = false;
	Indirection indirection;
	std::string contract_key;
	bool mutable_pointees = false;
	bool retained_pointees = false;
	bool view = false;
	std::string shape;	 // the xport::shapes name of the adapter that converts it
	bool contiguous = false; // its adapter has data()
};

enum class Form { Value, LRef, ConstLRef, Pointer, ConstPointer, UniquePtr, SharedPtr, WeakPtr };
enum class Own { Owned, Borrowed, Shared, Weak };
enum class ParentKind { Self, Param, Static, Unknown };
enum class Dir { In, Out, InOut };

struct Access {
	Own own = Own::Owned;
	ParentKind parent = ParentKind::Unknown;
	int parent_param = 0;
	bool writable = false;
	bool nullable = false;
};

enum class Layout { Default, Copy, View };

enum class ConstraintKind { Min, Max, OneOf, NonEmpty, Length, Finite, NonNull };

struct Constraint {
	ConstraintKind kind;
	std::vector<std::string> values;
	RepresentationSource by;
	std::string reason;
};

enum class Invocation { CallingThread, AnyThread };

struct InvocationContract {
	Invocation context = Invocation::CallingThread;
	RepresentationSource decided_by = RepresentationSource::Config;
	std::string reason;
};

struct TypeUse {
	int type = -1;
	Form form = Form::Value;
	std::string display;
	Access access;
	std::string why;
	RepresentationSource decided_by = RepresentationSource::Inferred;
	Layout layout = Layout::Default;
	std::vector<Constraint> constraints;
	std::optional<InvocationContract> invocation;
	std::string contract;
	Lifetime lifetime = Lifetime::Call;
	std::string holder; // the smart pointer type the library declares, for a smart-pointer form
};

struct Parameter {
	std::string name;
	TypeUse use;
	Dir dir = Dir::In;
	bool written_first = false;
};

struct Location {
	std::string file;
	int line = 0;
	std::string doc;
};

struct Field {
	std::string name;
	int type = -1;
};

struct ExportName {
	std::string name;
	RepresentationSource by = RepresentationSource::Inferred;
};

struct EnumDecl {
	std::string name;
	std::vector<std::string> scope;
	std::string cxx;
	std::vector<std::pair<std::string, int64_t>> enumerators;
	Location where;
	ExportName exported_as;
};

struct StructDecl {
	std::string name;
	std::vector<std::string> scope;
	std::string cxx;
	std::vector<Field> fields;
	Location where;
	ExportName exported_as;
	RepresentationSource representation_source = RepresentationSource::Inferred;
};

enum class FunctionKind { Free, Ctor, Method, Getter, Setter };

struct Thrown {
	std::string name; // readable: "std::runtime_error"
	std::string cxx;  // valid in a catch clause: "::std::runtime_error"
};

struct Function {
	std::string name;		// for a getter or setter, the field's name
	std::vector<std::string> scope; // enclosing namespaces and classes, outermost first
	FunctionKind kind = FunctionKind::Free;
	int owner = -1;		  // the class, for Ctor, Method, Getter and Setter
	std::string native_name;  // operator spelling when the exported name differs
	std::string helper;	  // called on the receiver in place of a member
	std::string pointer_type; // exact native function/member pointer type
	bool override_constructor = false;
	bool const_method = false;
	std::vector<Parameter> params;
	TypeUse ret;
	std::string native_qualified_name;
	std::string native_owner;
	RepresentationSource directive_source = RepresentationSource::Inferred;
	std::string directive_reason;
	bool status_only = false;
	bool noexcept_declared = false;
	std::vector<Thrown> throws;
	Location where;

	std::string qualified_name() const {
		std::string out;
		for (const std::string &s : scope) {
			out += s + "::";
		}

		return out + name;
	}
};

// A `layout = view` result that refers to the receiver's own vector: the consumer reads it in place. Only scalars
// by value may be passed, so that it can't refer into an argument's temporary copy.
struct Extraction;
bool lends_memory(const Extraction &model, const Function &f);

struct VirtualOverride {
	std::string name;
	int callback_type;
	bool pure;
	bool is_const;
	bool lvalue;
};

struct ClassDecl {
	std::string name;
	std::vector<std::string> scope;
	std::string cxx;
	bool copyable = false;
	std::vector<VirtualOverride> overrides;
	std::vector<int> bases;
	std::vector<int> upcasts;
	Location where;
	ExportName exported_as;
	RepresentationSource representation_source = RepresentationSource::Inferred;

	std::string qualified_name() const {
		std::string out;
		for (const std::string &s : scope) {
			out += s + "::";
		}

		return out + name;
	}
};

struct Skipped {
	std::string qualified_name;
	std::string file;
	int line = 0;
	std::string reason;
	bool quiet = false;
};

struct Warning {
	std::string qualified_name;
	std::string file;
	int line = 0;
	std::string message;
};

struct Extraction {
	std::vector<Type> types;
	std::vector<EnumDecl> enums;
	std::vector<StructDecl> structs;
	std::vector<ClassDecl> classes;
	std::vector<Function> functions;
	std::vector<Skipped> skipped;
	std::vector<Warning> warnings;
	std::set<std::string> adapter_files;
};

inline bool lends_memory(const Extraction &model, const Function &f) {
	const Type &ret = model.types[static_cast<size_t>(f.ret.type)];
	return f.kind == FunctionKind::Method && f.ret.layout == Layout::View && ret.kind == Kind::Array &&
	       (f.ret.form == Form::LRef || f.ret.form == Form::ConstLRef) && ret.contiguous &&
	       std::ranges::all_of(f.params, [&](const Parameter &p) {
		       return p.use.form == Form::Value &&
			      model.types[static_cast<size_t>(p.use.type)].kind == Kind::Scalar;
	       });
}

} // namespace xport

#endif
