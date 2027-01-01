#include <algorithm>
#include <array>
#include <cstdio>
#include <map>
#include <set>

#include "api/containers.hpp"
#include "api/infer.hpp"
#include "api/select.hpp"
#include "check.hpp"
#include "config.hpp"
#include "config/options.hpp"
#include "contracts/callback.hpp"
#include "contracts/consume.hpp"
#include "contracts/direction.hpp"
#include "contracts/engine.hpp"
#include "contracts/exception.hpp"
#include "contracts/ownership.hpp"
#include "contracts/pointer.hpp"
#include "contracts/pointer_resolver.hpp"
#include "emission/export_emit.hpp"
#include "emission/gad_emit.hpp"
#include "emission/plan.hpp"
#include "emission/symbol.hpp"
#include "emission/tar.hpp"
#include "gad.hpp"

using namespace xport;

struct Model {
	Extraction e;
	int unit, f64, i32, str, boolean;

	int add_type(Kind kind, std::string cxx, Dtype dtype = Dtype::I32, std::vector<int> args = {}, int decl = -1) {
		Type t;
		t.kind = kind;
		t.dtype = dtype;
		t.cxx = cxx;
		t.display = cxx;
		t.args = std::move(args);
		t.decl = decl;
		e.types.push_back(std::move(t));
		return static_cast<int>(e.types.size()) - 1;
	}

	Model() {
		unit = add_type(Kind::Unit, "void");
		f64 = add_type(Kind::Scalar, "double", Dtype::F64);
		i32 = add_type(Kind::Scalar, "int", Dtype::I32);
		boolean = add_type(Kind::Scalar, "bool", Dtype::Bool);
		str = add_type(Kind::String, "std::string");
	}

	static TypeUse use(int type, Form form = Form::Value) {
		TypeUse u;
		u.type = type;
		u.form = form;
		u.display = "T";
		return u;
	}

	Function &function(std::string name, std::vector<std::string> scope, std::vector<TypeUse> params, int ret,
			   std::string file = "/p/inc/toy.h", int line = 3) {
		Function f;
		f.name = std::move(name);
		f.scope = std::move(scope);
		for (size_t i = 0; i < params.size(); i++) {
			Parameter p;
			p.name = "p" + std::to_string(i);
			p.use = params[i];
			f.params.push_back(std::move(p));
		}

		f.ret = use(ret);
		f.ret.display = "R";
		f.where = {std::move(file), line, ""};
		e.functions.push_back(std::move(f));
		return e.functions.back();
	}
};

static Options options() {
	Options o;
	o.library = "toy";
	o.input = "/p/inc/toy.h";
	o.include_roots = {"/p/inc"};
	o.exclude_namespaces = {"detail", "internal"};
	return o;
}

TEST_SUITE_BEGIN("unit");

TEST_CASE("tar") {
	auto a = write_tar({{"b/y.txt", "2"}, {"a.txt", "hello"}});
	auto b = write_tar({{"a.txt", "hello"}, {"b/y.txt", "2"}});
	CHECK_FOR("the archive does not depend on entry order", a && b && *a == *b);
	CHECK_FOR("two small files take a header and a block each, then two empty blocks",
		  a && a->size() == 2 * 512 + 512 + 512 + 1024);
	CHECK_FOR("sorted, ustar magic", a && a->substr(0, 5) == "a.txt" && a->substr(257, 5) == "ustar");
	CHECK_FOR("mtime is 0", a && a->substr(136, 12) == std::string("00000000000\0", 12));
	CHECK_FOR("bad paths and duplicates are refused",
		  !write_tar({{"/abs", ""}}) && !write_tar({{"a/../b", ""}}) && !write_tar({{"a", ""}, {"a", ""}}));
	std::string deep;
	for (int i = 0; i < 12; i++) {
		deep += "directory/";
	}

	CHECK_FOR("a long path splits into prefix and name", write_tar({{deep + "f.txt", "x"}}).has_value());
	const std::string unsplittable(300, 'x');
	auto pax = write_tar({{unsplittable, "x"}});
	CHECK_FOR("an unsplittable path goes in a pax header: header, record block, "
		  "header, data block, end",
		  pax && pax->size() == 512 + 512 + 512 + 512 + 1024 && (*pax)[156] == 'x' &&
		      pax->find(" path=" + unsplittable + "\n") != std::string::npos);
}

TEST_CASE("symbol") {
	Model m;
	const Function add = m.function("add", {"m"}, {Model::use(m.f64), Model::use(m.f64)}, m.f64);
	const Function other = m.function("add", {"m"}, {Model::use(m.f64)}, m.f64);
	const Function by_ref = m.function("add", {"m"}, {Model::use(m.f64, Form::ConstLRef)}, m.f64);
	CHECK_FOR("canonical signature", canonical_signature(m.e, add) == "m::add(f64,f64)->f64");
	const std::string s = export_symbol("toy", m.e, add);
	CHECK_FOR("symbol shape",
		  s.starts_with("xp_toy__m_add__") && s.size() == std::string("xp_toy__m_add__").size() + 8);
	CHECK_FOR("the signature is part of the symbol", s != export_symbol("toy", m.e, other));
	CHECK_FOR("how a parameter is passed is too",
		  export_symbol("toy", m.e, other) != export_symbol("toy", m.e, by_ref));
	// `a::b_c` and `a_b::c` flatten alike but must not collide
	CHECK_FOR("flattened names still differ by hash",
		  export_symbol("t", m.e, m.function("b_c", {"a"}, {}, m.unit)) !=
		      export_symbol("t", m.e, m.function("c", {"a_b"}, {}, m.unit)));
	std::set<std::string> seen;
	for (int type : {m.f64, m.i32, m.boolean, m.str}) {
		seen.insert(export_symbol("t", m.e, m.function("f", {}, {Model::use(type)}, m.unit)));
	}

	CHECK_FOR("every parameter type gives a different symbol", seen.size() == 4);
	Function getter = m.function("x", {"C"}, {}, m.i32), setter = m.function("x", {"C"}, {}, m.unit),
		 method = m.function("x", {"C"}, {}, m.i32);
	getter.kind = FunctionKind::Getter;
	setter.kind = FunctionKind::Setter;
	method.kind = FunctionKind::Method;
	CHECK_FOR("getter, setter and method have different symbols",
		  std::set<std::string>{export_symbol("t", m.e, getter), export_symbol("t", m.e, setter),
					export_symbol("t", m.e, method)}
			  .size() == 3);
}

TEST_CASE("overload order") {
	Model m;
	const int long_type = m.add_type(Kind::Scalar, "long", Dtype::I64);
	const int long_long_type = m.add_type(Kind::Scalar, "long long", Dtype::I64);
	for (int type : {m.i32, long_type, long_long_type}) {
		m.function("over", {}, {Model::use(type)}, m.unit);
	}

	std::array<size_t, 3> order{0, 1, 2};
	const Options opts = options();
	std::map<int, std::string> expected;
	do {
		Extraction model = m.e;
		for (size_t i = 0; i < order.size(); i++) {
			model.functions[i] = m.e.functions[order[i]];
		}

		const auto selection = select(opts, std::move(model));
		auto plan = make_plan(opts, selection);
		CHECK_FOR("same-width overloads have distinct export symbols", plan.has_value());
		if (!plan) {
			return;
		}

		std::map<int, std::string> symbols;
		for (size_t i = 0; i < selection.model.functions.size(); i++) {
			symbols.emplace(selection.model.functions[i].params.front().use.type, plan->symbols[i]);
		}

		if (expected.empty()) {
			expected = symbols;
		}

		CHECK_FOR("reordering overloads cannot change their symbols", symbols == expected);
	} while (std::ranges::next_permutation(order).found);
}

TEST_CASE("select") {
	Model m;
	m.function("b", {}, {}, m.unit);
	m.function("a", {}, {}, m.unit);
	m.function("hidden", {"detail"}, {}, m.unit);
	m.function("far", {}, {}, m.unit, "/elsewhere/x.h");
	m.function("over", {}, {Model::use(m.i32)}, m.unit, "/p/inc/sub/o.h");
	m.function("over", {}, {Model::use(m.f64)}, m.unit, "/p/inc/sub/o.h", 9);
	const Selection s = select(options(), std::move(m.e));
	const auto &fs = s.model.functions;
	CHECK_FOR("selected functions are sorted by name", fs.size() == 4 && fs[0].name == "a" && fs[1].name == "b");
	CHECK_FOR("include spelling is relative to the include root",
		  !s.includes.empty() && s.includes.back() == "toy.h");
	int quiet = 0, loud = 0;
	for (const Skipped &k : s.model.skipped) {
		(k.quiet ? quiet : loud)++;
	}

	CHECK_FOR("only the excluded and out-of-root functions are skipped", quiet == 2 && loud == 0);
	CHECK_FOR("overloaded functions contribute their include",
		  std::ranges::find(s.includes, "sub/o.h") == s.includes.begin());
}

TEST_CASE("class select") {
	Model m;
	ClassDecl c;
	c.name = "C";
	c.cxx = "::C";
	c.where = {"/p/inc/toy.h", 1, ""};
	m.e.classes.push_back(c);
	const int cls = m.add_type(Kind::Class, "::C", Dtype::I32, {}, 0);
	Function &method = m.function("x", {"C"}, {}, m.i32);
	method.kind = FunctionKind::Method;
	method.owner = 0;
	Function &getter = m.function("x", {"C"}, {}, m.i32);
	getter.kind = FunctionKind::Getter;
	getter.owner = 0;
	for (int i = 0; i < 2; i++) {
		Function &ctor = m.function(
		    "new", {"C"}, i == 0 ? std::vector<TypeUse>{} : std::vector<TypeUse>{Model::use(m.i32)}, cls);
		ctor.kind = FunctionKind::Ctor;
		ctor.owner = 0;
	}

	const Selection s = select(options(), std::move(m.e));
	CHECK_FOR("the field named like a method is dropped and both constructors remain",
		  s.model.functions.size() == 3 && s.model.functions[0].kind == FunctionKind::Method);
	int loud = 0;
	for (const Skipped &k : s.model.skipped) {
		loud += k.quiet ? 0 : 1;
	}

	CHECK_FOR("the field is reported", loud == 1);
}

struct Row {
	const char *name;
	Kind type;
	Form form;
	bool result;
	Own own;
	bool writable;
	bool nullable;
	Dir dir;
};

TEST_CASE("inference table") {
	const Row rows[] = {
	    {"class by value, parameter", Kind::Class, Form::Value, false, Own::Owned, true, false, Dir::In},
	    {"const T&, parameter", Kind::Class, Form::ConstLRef, false, Own::Borrowed, false, false, Dir::In},
	    {"T&, parameter", Kind::Class, Form::LRef, false, Own::Borrowed, true, false, Dir::In},
	    {"const T*, parameter", Kind::Class, Form::ConstPointer, false, Own::Borrowed, false, true, Dir::In},
	    {"T*, parameter", Kind::Class, Form::Pointer, false, Own::Borrowed, true, true, Dir::In},
	    {"unique_ptr, parameter", Kind::Class, Form::UniquePtr, false, Own::Owned, true, true, Dir::In},
	    {"shared_ptr, parameter", Kind::Class, Form::SharedPtr, false, Own::Shared, true, true, Dir::In},
	    {"weak_ptr, parameter", Kind::Class, Form::WeakPtr, false, Own::Weak, true, false, Dir::In},
	    {"class by value, result", Kind::Class, Form::Value, true, Own::Owned, true, false, Dir::In},
	    {"unique_ptr, result", Kind::Class, Form::UniquePtr, true, Own::Owned, true, true, Dir::In},
	    {"shared_ptr, result", Kind::Class, Form::SharedPtr, true, Own::Shared, true, true, Dir::In},
	    {"const T&, result", Kind::Class, Form::ConstLRef, true, Own::Borrowed, false, false, Dir::In},
	    {"T*, result", Kind::Class, Form::Pointer, true, Own::Borrowed, true, true, Dir::In},
	    {"string by value, parameter", Kind::String, Form::Value, false, Own::Owned, false, false, Dir::In},
	    {"const string&, parameter", Kind::String, Form::ConstLRef, false, Own::Borrowed, false, false, Dir::In},
	    {"string&, parameter", Kind::String, Form::LRef, false, Own::Borrowed, true, false, Dir::InOut},
	    {"int&, parameter", Kind::Scalar, Form::LRef, false, Own::Borrowed, true, false, Dir::InOut},
	    {"string, result", Kind::String, Form::Value, true, Own::Owned, false, false, Dir::In},
	};

	for (const Row &row : rows) {
		Model m;
		ClassDecl c;
		c.name = "C";
		m.e.classes.push_back(c);
		const int type = row.type == Kind::Class    ? m.add_type(Kind::Class, "::C", Dtype::I32, {}, 0)
				 : row.type == Kind::String ? m.str
							    : m.i32;
		Function &f = row.result ? m.function("f", {}, {}, type)
					 : m.function("f", {}, {Model::use(type, row.form)}, m.unit);
		if (row.result) {
			f.ret.form = row.form;
		}

		infer(m.e);
		const TypeUse &use = row.result ? m.e.functions[0].ret : m.e.functions[0].params[0].use;
		const Dir dir = row.result ? Dir::In : m.e.functions[0].params[0].dir;
		const bool ok = use.access.own == row.own && use.access.writable == row.writable &&
				use.access.nullable == row.nullable && dir == row.dir && !use.why.empty();
		if (!ok) {
			std::fprintf(stderr, "inference row: %s\n", row.name);
		}

		CHECK_FOR("inference table row", ok);
	}

	{
		Model m;
		Function &f = m.function("f", {}, {Model::use(m.str, Form::LRef)}, m.unit);
		f.params[0].written_first = true;
		infer(m.e);
		CHECK_FOR("assigned before read: Out", m.e.functions[0].params[0].dir == Dir::Out);
	}

	{
		Model m;
		ClassDecl c;
		c.name = "C";
		m.e.classes.push_back(c);
		const int cls = m.add_type(Kind::Class, "::C", Dtype::I32, {}, 0);
		Function &method = m.function("g", {"C"}, {}, cls);
		method.kind = FunctionKind::Method;
		method.owner = 0;
		method.ret.form = Form::LRef;
		m.function("h", {}, {}, cls).ret.form = Form::LRef;
		Function &pointer = m.function("p", {"C"}, {}, cls);
		pointer.kind = FunctionKind::Method;
		pointer.owner = 0;
		pointer.ret.form = Form::Pointer;
		infer(m.e);
		CHECK_FOR("a method's reference result is Borrowed Self",
			  m.e.functions[0].ret.access.parent == ParentKind::Self);
		CHECK_FOR("a free function's is Borrowed Unknown, with a warning",
			  m.e.functions[1].ret.access.parent == ParentKind::Unknown && m.e.warnings.size() == 1);
		CHECK_FOR("the borrowed raw member-pointer convention produces no extra warning",
			  m.e.functions[2].ret.access.parent == ParentKind::Self && m.e.warnings.size() == 1);
	}
}

static Plan plan_of(const Options &o, const Selection &s) {
	auto plan = make_plan(o, s);
	if (!plan) {
		FAIL("plan: " << plan.error());
	}

	return std::move(*plan);
}

TEST_CASE("gad") {
	Model m;
	m.function("add", {}, {Model::use(m.f64), Model::use(m.f64)}, m.f64);
	m.function("count", {}, {}, m.i32);
	m.function("reset", {}, {}, m.unit);
	const Options o = options();
	Selection s = select(o, std::move(m.e));
	infer(s.model);
	const Plan plan = plan_of(o, s);
	auto cbor = build_gad_cbor(plan);
	CHECK_FOR("GAD builds", cbor.has_value());
	if (!cbor) {
		return;
	}

	auto graph = gad::Graph::of_cbor(*cbor);
	CHECK_FOR("the generated reader accepts the frontend's GAD", graph.has_value());
	if (!graph) {
		return;
	}

	const gad::Api &api = (*graph)[graph->root()];
	CHECK_FOR("api header", api.library == "toy" && api.export_header == "xp_toy.h" && api.functions.size() == 3);
	CHECK_FOR("f64, i32 and void are one node each, shared by every use", api.types.size() == 3);
	const gad::Function &add = (*graph)[api.functions[0]];
	CHECK_FOR("add: symbol is data, its three f64 uses share a node",
		  add.name == "add" && add.export_symbol == plan.symbols[0] && add.params.size() == 2 &&
		      add.params[0].ty.ty == add.params[1].ty.ty && add.params[0].ty.ty == add.ret.ty);
	CHECK_FOR("origin", add.origin.decided_by == gad::Decider::Inferred && add.origin.loc == "toy.h:3");
	CHECK_FOR("every use carries its access and the reason",
		  add.params[0].dir == gad::Direction::In && !add.params[0].ty.why.because.empty());
	CHECK_FOR("void result",
		  std::holds_alternative<gad::TypeKind::Unit>((*graph)[(*graph)[api.functions[2]].ret.ty].kind.v));
}

TEST_CASE("sharing") {
	Model m;
	const int view = m.add_type(Kind::String, "std::string_view");
	m.e.types[static_cast<size_t>(view)].view = true;
	const int opt_str = m.add_type(Kind::Optional, "std::optional<std::string>", Dtype::I32, {m.str});
	const int opt_view = m.add_type(Kind::Optional, "std::optional<std::string_view>", Dtype::I32, {view});
	m.function("f", {}, {Model::use(m.str), Model::use(view), Model::use(opt_str), Model::use(opt_view)}, m.unit);
	const Options o = options();
	Selection s = select(o, std::move(m.e));
	infer(s.model);
	const Plan plan = plan_of(o, s);
	CHECK_FOR("string and string_view share a type",
		  plan.gad_of[static_cast<size_t>(m.str)] == plan.gad_of[static_cast<size_t>(view)]);
	CHECK_FOR("so do the optionals of them",
		  plan.gad_of[static_cast<size_t>(opt_str)] == plan.gad_of[static_cast<size_t>(opt_view)]);
	const std::string header = layer2_header(plan);
	CHECK_FOR("the shared optional is declared once",
		  header.find("xp_toy__opt0") != std::string::npos && header.find("xp_toy__opt1") == std::string::npos);
}

TEST_CASE("config") {
	config::Builder b;
	auto [root, ticket] = b.declare_settings();
	b.define_settings(std::move(ticket), config::Settings{"toy",
							      config::Input{config::Input::Header{"/p/toy.h"}},
							      {"-Ix"},
							      {"/p"},
							      {"detail"},
							      config::ExceptionNames::PreferRtti});

	auto cbor = b.finish_cbor(root);
	CHECK_FOR("config builds", cbor.has_value());
	if (!cbor) {
		return;
	}

	auto o = options_from_config(*cbor);
	CHECK_FOR("Config reads back into Options", o && o->library == "toy" && o->header_mode &&
							o->input == "/p/toy.h" &&
							o->flags == std::vector<std::string>{"-Ix"} &&
							o->include_roots == std::vector<std::string>{"/p"} &&
							o->exclude_namespaces == std::vector<std::string>{"detail"} &&
							o->exception_names == ExceptionNames::PreferRtti);
	config::Builder c;
	auto [croot, cticket] = c.declare_settings();
	c.define_settings(std::move(cticket),
			  config::Settings{"toy",
					   config::Input{config::Input::CompileCommands{"/b/cc.json"}},
					   {},
					   {"/p"},
					   {},
					   config::ExceptionNames::Hardcoded});

	auto commands = options_from_config(c.finish_cbor(croot).value_or(""));
	CHECK_FOR("compile_commands input", commands && !commands->header_mode && commands->input == "/b/cc.json" &&
						commands->exception_names == ExceptionNames::Hardcoded);
	const auto bad = options_from_config("not cbor");
	CHECK_FOR("a bad document is an error", !bad && bad.error().find("invalid") != std::string::npos);
}

TEST_CASE("export shim") {
	Model m;
	m.function("add", {"m"}, {Model::use(m.f64), Model::use(m.f64)}, m.f64);
	m.function("count", {}, {}, m.i32);
	m.function("flag", {}, {Model::use(m.boolean)}, m.boolean);
	m.function("greet", {}, {Model::use(m.str, Form::ConstLRef)}, m.str);
	m.function("bump", {}, {Model::use(m.i32, Form::LRef)}, m.unit);
	const Options o = options();
	Selection s = select(o, std::move(m.e));
	infer(s.model);
	const Plan plan = plan_of(o, s);
	const auto &fs = s.model.functions; // sorted by name: bump, count, flag, greet, m::add
	CHECK_FOR("sorted", fs[0].name == "bump" && fs[4].name == "add");
	const std::string h = layer2_header(plan);
	CHECK_FOR("layer 2 prototype for add (scalars by value, result through out, "
		  "trailing err)",
		  h.find("xp_status " + plan.symbols[4] + "(double a0, double a1, double *out, xp_error **err);") !=
		      std::string::npos);
	CHECK_FOR("layer 2: count takes no arguments",
		  h.find("xp_status " + plan.symbols[1] + "(int32_t *out, xp_error **err);") != std::string::npos);
	CHECK_FOR("bool is uint8_t", h.find("xp_status " + plan.symbols[2] +
					    "(uint8_t a0, uint8_t *out, xp_error **err);") != std::string::npos);
	CHECK_FOR("a string result comes with the release that frees what it views",
		  h.find("xp_status " + plan.symbols[3] +
			 "(xp_str a0, xp_str *out, xp_release *release, xp_error **err);") != std::string::npos);
	CHECK_FOR("an in/out scalar goes in by value and comes back through out0, with "
		  "no release",
		  h.find("xp_status " + plan.symbols[0] + "(int32_t a0, int32_t *out0, xp_error **err);") !=
		      std::string::npos);
	const std::string cpp = layer1_source(plan);
	CHECK_FOR("layer 1 converts each argument and calls the qualified provider "
		  "function",
		  cpp.find("*out = static_cast<double>(::m::add(std::move(p0), "
			   "std::move(p1)));") != std::string::npos &&
		      cpp.find("auto p0 = static_cast<double>(a0);") != std::string::npos);
	CHECK_FOR("layer 1 runs every call inside xport::guard, which turns exceptions "
		  "into errors",
		  cpp.find("const xp_status status = xport::guard<xport::NameSource::PreferHardcoded>(err, "
			   "{}, [&] {") != std::string::npos &&
		      cpp.find("#include \"xport_cxx.hpp\"") != std::string::npos);
	CHECK_FOR("provider include, bool conversions",
		  cpp.find("#include \"toy.h\"") != std::string::npos &&
		      cpp.find("*out = static_cast<uint8_t>((::flag(std::move(p0))) ? 1 "
			       ": 0);") != std::string::npos);
	CHECK_FOR("a string result is built in a box the consumer releases",
		  cpp.find("*out = strings.copy(xport::adapt<std::string>::read(::greet(std::as_const(p0))));") !=
			  std::string::npos &&
		      cpp.find("*release = xport::release_of(std::move(box));") != std::string::npos);
	const auto files = export_files(plan);
	CHECK_FOR("the frontend emits layer 2 and layer 1 only: the runtime headers are "
		  "the driver's",
		  files.size() == 2 && files[0].path == "xp_toy.h" && files[1].path == "xp_toy.cpp");
}

TEST_CASE("export shim enforces constraints") {
	Model m;
	TypeUse argument = Model::use(m.i32);
	argument.constraints.push_back({ConstraintKind::Min, {"1"}, RepresentationSource::Inferred, "the minimum"});
	TypeUse result = Model::use(m.i32);
	result.constraints.push_back({ConstraintKind::Max, {"9"}, RepresentationSource::Inferred, "the maximum"});
	Function &f = m.function("bounded", {}, {argument}, m.i32);
	f.ret = result;
	const Options o = options();
	Selection s = select(o, std::move(m.e));
	infer(s.model);
	const Plan plan = plan_of(o, s);
	const std::string name = s.model.functions[0].params[0].name;
	const std::string cpp = layer1_source(plan);
	CHECK_FOR("the check is not behind a macro", cpp.find("XPORT_CHECKED") == std::string::npos);
	CHECK_FOR("an argument violation names the parameter",
		  cpp.find("XP_ERR_CONSTRAINT, \"violates the minimum\", \"" + name + "\"") != std::string::npos);
	CHECK_FOR("a result violation says it is the result",
		  cpp.find("XP_ERR_RESULT_CONSTRAINT, \"violates the maximum\", \"result\"") != std::string::npos);
}

TEST_CASE("exception") {
	Model m;
	Function &f = m.function("risky", {}, {}, m.unit);
	f.throws = {{"lib::Specific", "::lib::Specific"}, {"lib::Base", "::lib::Base"}};
	Options o = options();
	o.exception_names = ExceptionNames::Hardcoded;
	Selection s = select(o, std::move(m.e));
	infer(s.model);
	const Plan plan = plan_of(o, s);
	const std::string cpp = layer1_source(plan);
	CHECK_FOR("the listed exception types are catch clauses, derived before base, "
		  "with their literal names",
		  cpp.find("xport::guard<xport::NameSource::Hardcoded, ::lib::Specific, "
			   "::lib::Base>(err, { \"lib::Specific\", \"lib::Base\" }") != std::string::npos);
	CHECK_FOR("no RTTI requirement unless asked for", cpp.find("#error") == std::string::npos);
	o.exception_names = ExceptionNames::Rtti;
	CHECK_FOR("rtti mode refuses an export shim compiled without RTTI",
		  layer1_source(plan_of(o, s)).find("#error") != std::string::npos);
	auto cbor = build_gad_cbor(plan);
	auto graph = gad::Graph::of_cbor(cbor.value_or(""));
	CHECK_FOR("the GAD reads back", graph.has_value());
	if (graph) {
		const gad::Api &api = (*graph)[graph->root()];
		CHECK_FOR("the GAD records the names",
			  (*graph)[api.functions[0]].throws == std::vector<std::string>{"lib::Specific", "lib::Base"});
	}
}

static std::string refusal(const PointerSite &site, const char *configured, const char *inline_facts = "") {
	auto facts = parse_pointer_facts(configured);
	auto stated = parse_pointer_facts(inline_facts);
	if (!facts || !stated) {
		return "bad facts";
	}

	// Supply the defaults explicitly to test validation in isolation.
	if (!facts->nullable && !site.reference && facts->extent == ExtentKind::One) {
		facts->nullable = true;
	}

	if (!facts->writable && !site.pointee_const) {
		facts->writable = true;
	}

	auto resolved = assemble_pointer(site, *facts, *stated);
	return resolved ? "" : resolved.error();
}

static bool mentions(const std::string &text, const char *needle) { return text.find(needle) != std::string::npos; }

TEST_CASE("pointer") {
	CHECK_FOR("facts parse with spaces", parse_pointer_facts("extent:param:n, lifetime:object").has_value());
	CHECK_FOR("bad facts are refused, not ignored",
		  !parse_pointer_facts("extent:0").has_value() && !parse_pointer_facts("lifetime:later").has_value() &&
		      !parse_pointer_facts("speed:fast").has_value() && !parse_pointer_facts("extent").has_value());
	auto entries = parse_pointer_entries({"lib::f#xs#elem=extent:one", "lib::g#r=lifetime:call"});
	CHECK_FOR("configured entries split into declaration, parameter and path",
		  entries && entries->size() == 2 && (*entries)[0].path == "elem" && (*entries)[1].path.empty());
	CHECK_FOR("an entry needs a parameter", !parse_pointer_entries({"lib::f=extent:one"}).has_value());
	PointerSite site;
	site.declaration = "lib::f";
	site.where = "parameter 'xs'";
	site.parameters = {"xs", "n"};
	site.self_index = 0;
	site.top_level_parameter = true;
	site.pointee_const = true;
	CHECK_FOR("a pointer with no extent is refused", mentions(refusal(site, ""), "missing pointer fact 'extent'"));
	CHECK_FOR("an input pointer with no lifetime is refused",
		  mentions(refusal(site, "extent:one"), "missing pointer fact 'lifetime'"));
	CHECK_FOR("extent and lifetime are enough for a read-only pointer",
		  refusal(site, "extent:one,lifetime:call").empty());
	CHECK_FOR("facts combine across sources", refusal(site, "extent:one", "lifetime:call").empty());
	auto resolved = assemble_pointer(site, *parse_pointer_facts("extent:one,nullable:true,lifetime:program"),
					 *parse_pointer_facts("lifetime:call"));
	CHECK_FOR("an inline fact wins over a configured one",
		  resolved && resolved->lifetime == Lifetime::Call &&
		      resolved->decided_by == RepresentationSource::Inline);
	resolved = assemble_pointer(site, *parse_pointer_facts("extent:one,nullable:true,lifetime:call"), {});
	CHECK_FOR("a configured fact is attributed to the config",
		  resolved && resolved->decided_by == RepresentationSource::Config);
	PointerSite reference = site;
	reference.reference = true;
	CHECK_FOR("assembly requires a resolved reference lifetime",
		  mentions(refusal(reference, ""), "missing pointer fact 'lifetime'"));
	resolved = assemble_pointer(reference, *parse_pointer_facts("lifetime:call"), {});
	CHECK_FOR("the type establishes one non-null value and the contract supplies the lifetime",
		  resolved && resolved->extent == ExtentKind::One && !resolved->nullable &&
		      resolved->lifetime == Lifetime::Call);
	CHECK_FOR("a reference cannot be made nullable",
		  mentions(refusal(reference, "nullable:true"), "cannot be nullable"));
	PointerSite writable = site;
	writable.pointee_const = false;
	CHECK_FOR("a lone writable pointer is unique by construction",
		  refusal(writable, "extent:one,lifetime:call").empty());
	CHECK_FOR("a source can narrow mutability",
		  refusal(writable, "extent:one,lifetime:call", "writable:true").empty() &&
		      refusal(writable, "extent:one,lifetime:call,writable:false").empty());
	CHECK_FOR("a source cannot widen it",
		  mentions(refusal(site, "extent:one,lifetime:call,writable:true"), "contradicts the const pointee"));
	writable.has_object = true;
	CHECK_FOR("retained writable storage is refused",
		  mentions(refusal(writable, "extent:one,lifetime:object"), "cannot outlive the call"));
	site.has_object = false;
	CHECK_FOR("object storage needs an object to hold it",
		  mentions(refusal(site, "extent:one,lifetime:object"), "lifetime:object needs"));
	site.has_object = true;
	CHECK_FOR("and has it with a receiver", refusal(site, "extent:one,lifetime:object").empty());
	PointerSite nested = writable;
	nested.nested = true;
	nested.top_level_parameter = false;
	CHECK_FOR("writable pointers in one value must say whether they alias",
		  mentions(refusal(nested, "extent:one,lifetime:call"), "missing pointer fact 'alias'"));
	CHECK_FOR("alias:unique is accepted", refusal(nested, "extent:one,lifetime:call,alias:unique").empty());
	CHECK_FOR("alias:identity is refused until the export shim can honor it",
		  mentions(refusal(nested, "extent:one,lifetime:call,alias:identity"), "alias:identity"));
	nested.pointee_const = true;
	CHECK_FOR("read-only pointers cannot alias observably", refusal(nested, "extent:one,lifetime:call").empty());
	PointerSite buffer = site;
	CHECK_FOR("an extent parameter must exist",
		  mentions(refusal(buffer, "extent:param:missing,lifetime:call"), "must name another parameter"));
	resolved = assemble_pointer(buffer, *parse_pointer_facts("extent:param:n,lifetime:call"), {});
	CHECK_FOR("an extent parameter resolves to its index; a buffer is not null",
		  resolved && resolved->param == 1 && !resolved->nullable);
	CHECK_FOR("a buffer is not nullable",
		  mentions(refusal(buffer, "extent:3,lifetime:call,nullable:true"), "cannot be nullable"));
	buffer.top_level_parameter = false;
	CHECK_FOR("a parameter extent only applies to a whole parameter",
		  mentions(refusal(buffer, "extent:param:n,lifetime:call"), "whole parameter"));
	PointerSite output = site;
	output.input = false;
	CHECK_FOR("a read pointer needs no lifetime: it is copied", refusal(output, "extent:one").empty());
	CHECK_FOR("and has no other",
		  mentions(refusal(output, "extent:one,lifetime:object"), "lifetime:object is not possible"));
	output.pointee_const = false;
	CHECK_FOR("a writable pointer into provider storage is refused",
		  mentions(refusal(output, "extent:one"), "write-through"));
	CHECK_FOR("unless it is declared a snapshot", refusal(output, "extent:one,writable:false").empty());
}

static contracts::Schema toy_schema() {
	contracts::Schema schema;
	schema.noun = "toy";
	schema.fields = {{"site.big", contracts::ValueType::Bool, {}},
			 {"site.kind",
			  contracts::ValueType::Choice,
			  {{"a", contracts::Value{std::string("a")}}, {"b", contracts::Value{std::string("b")}}}}};

	contracts::FactDef size;
	size.name = "size";
	size.tags = {"small", "large"};
	contracts::FactDef flag;
	flag.name = "flag";
	flag.type = contracts::ValueType::Bool;
	flag.depends_on = {"size"};
	flag.required = [](const contracts::Site &, const contracts::FactSet &) { return true; };
	flag.missing = [](const contracts::Site &) { return std::string("missing toy fact 'flag'"); };
	// declared before size so the dependency, not the order, must put size first
	schema.facts = {flag, size};
	schema.constraints.push_back({"large-is-unflagged",
				      [](const contracts::Site &, const contracts::FactSet &facts,
					 const contracts::Origins &) -> std::optional<std::string> {
					      const auto size = facts.find("size");
					      const auto flag = facts.find("flag");
					      if (size != facts.end() && flag != facts.end() &&
						  std::get<std::string>(size->second) == "large" &&
						  std::get<bool>(flag->second)) {
						      return "a large value cannot be flagged";
					      }

					      return std::nullopt;
				      }});

	return schema;
}

static contracts::Site toy_site(bool big) {
	contracts::Site site;
	site.where = "toy site";
	site.fields["site.big"] = contracts::Value{big};
	site.fields["site.kind"] = contracts::Value{std::string("a")};
	return site;
}

TEST_CASE("engine") {
	using contracts::Value;
	auto engine = contracts::Engine::make(toy_schema());
	CHECK_FOR("a fact resolves after the facts it depends on",
		  engine && engine->order() == std::vector<std::string>{"size", "flag"});
	CHECK_FOR("rules that read a resolved fact load",
		  engine && engine
				->add_rules(contracts::Tier::Profile,
					    {"p/flag: resolved.size == 'small' => flag:true",
					     "p/large: site.big => size:large", "p/small: not site.big => size:small"})
				.has_value());

	auto small = engine->resolve(toy_site(false), {});
	CHECK_FOR("a rule reads the fact resolved before it, and the origin names the rule",
		  small && small->facts.at("flag") == Value{true} && small->origins.at("flag").source == "p/flag" &&
		      small->origins.at("flag").kind == contracts::Origin::Kind::ProfileRule);
	auto large = engine->resolve(toy_site(true), {});
	CHECK_FOR("an unknown fact is not false: no rule answered, so a required fact is missing",
		  !large && large.error().find("missing toy fact 'flag'") != std::string::npos);
	auto stated = engine->resolve(toy_site(true), {{"annotation", {{"flag", Value{false}}}}});
	CHECK_FOR("an explicit false is a value",
		  stated && stated->facts.at("flag") == Value{false} &&
		      stated->origins.at("flag").kind == contracts::Origin::Kind::Explicit);
	auto conflict = engine->resolve(toy_site(true), {{"annotation", {{"flag", Value{true}}}}});
	CHECK_FOR("a client constraint is reported at the site",
		  !conflict && conflict.error().find("toy site: a large value") == 0);
	auto overridden = engine->resolve(
	    toy_site(false), {{"annotation", {{"size", Value{std::string("large")}}}},
			      {"config", {{"size", Value{std::string("small")}}, {"flag", Value{false}}}}});

	CHECK_FOR("layers win fact by fact, strongest first",
		  overridden && overridden->facts.at("size") == Value{std::string("large")} &&
		      overridden->origins.at("size").source == "annotation" &&
		      overridden->origins.at("flag").source == "config");
	contracts::Site with_evidence = toy_site(true);
	with_evidence.evidence["size"] = {Value{std::string("small")}, "evidence: a test"};
	auto observed = engine->resolve(with_evidence, {});
	CHECK_FOR("evidence answers before any rule",
		  observed && observed->origins.at("size").kind == contracts::Origin::Kind::Evidence &&
		      observed->reasons.size() == 2);
	CHECK_FOR("profile rules are never reported as unused", engine->unused_rules().empty());
	auto tiers = contracts::Engine::make(toy_schema());
	CHECK_FOR("project rules load",
		  tiers && tiers
			       ->add_rules(contracts::Tier::Project,
					   {"mine/any: site.big => size:small, flag:false",
					    "mine/kind: site.big and site.kind == 'a' => size:large",
					    "mine/idle: not site.big => flag:true"})
			       .has_value());

	auto picked = tiers->resolve(toy_site(true), {});
	CHECK_FOR("rules contribute different facts to one site and the more specific wins",
		  picked && picked->facts.at("size") == Value{std::string("large")} &&
		      picked->facts.at("flag") == Value{false} && picked->project_rule);
	CHECK_FOR("a project rule that answered nothing is reported",
		  tiers->unused_rules() == std::vector<std::string>{"toy rule 'mine/idle' answered no question"});
	auto tie = contracts::Engine::make(toy_schema());
	CHECK_FOR(
	    "equally specific rules that disagree are an error",
	    tie &&
		tie->add_rules(contracts::Tier::Project, {"a: site.big => size:small", "b: site.big => size:large"})
		    .has_value() &&
		tie->resolve(toy_site(true), {}).error().find("equally specific and disagree about size") !=
		    std::string::npos);
	auto strict_schema = contracts::Engine::make(toy_schema());
	CHECK_FOR("an unknown value is refused when the rule loads",
		  strict_schema->add_rules(contracts::Tier::Project, {"r: site.kind == 'c' => size:large"})
			  .error()
			  .find("'c' is not a value of site.kind") != std::string::npos);
	CHECK_FOR("an invalid value, field, fact or empty assignment is refused",
		  !strict_schema->add_rules(contracts::Tier::Project, {"r: site.big => size:huge"}).has_value() &&
		      !strict_schema->add_rules(contracts::Tier::Project, {"r: site.nope => size:large"}).has_value() &&
		      !strict_schema->add_rules(contracts::Tier::Project, {"r: site.big => weight:3"}).has_value() &&
		      !strict_schema->add_rules(contracts::Tier::Project, {"r: site.big =>"}).has_value());
	auto own = strict_schema->add_rules(contracts::Tier::Project, {"loop: resolved.size == 'small' => size:large"});
	CHECK_FOR("a rule cannot set a fact from its own resolution", !own);
	auto cyclic = strict_schema->add_rules(contracts::Tier::Project, {"a: resolved.flag => size:large"});
	CHECK_FOR("rules that make facts depend on each other in a cycle are diagnosed",
		  !cyclic && cyclic.error().find("cyclic") != std::string::npos &&
		      cyclic.error().find("flag -> size -> flag") != std::string::npos);
	CHECK_FOR("a refused rule set leaves the engine usable",
		  strict_schema->add_rules(contracts::Tier::Project, {"ok: site.big => size:large"}).has_value());
	contracts::Schema bad = toy_schema();
	bad.facts[1].depends_on = {"flag"};
	CHECK_FOR("a cycle in the definitions is diagnosed", !contracts::Engine::make(bad).has_value());
	bad = toy_schema();
	bad.facts[1].depends_on = {"nothing"};
	CHECK_FOR("so is a dependency on a fact nobody defines", !contracts::Engine::make(bad).has_value());
}

TEST_CASE("callback") {
	CHECK_FOR("an invocation context is one of the two the schema names",
		  parse_callback_facts("invocation:any_thread").has_value() &&
		      !parse_callback_facts("invocation:sometimes").has_value() &&
		      !parse_callback_facts("speed:fast").has_value());
	CHECK_FOR("a contract needs a parameter",
		  !CallbackContractResolver::make({"lib::f=invocation:any_thread"}).has_value());
	auto resolver =
	    CallbackContractResolver::make({"lib::f#cb=invocation:any_thread", "lib::g#cb=invocation:calling_thread",
					    "lib::nowhere#cb=invocation:any_thread"});

	CHECK_FOR("callback contracts load", resolver.has_value());
	CallbackSite site;
	site.declaration = "lib::f";
	site.instance = "t.h:1";
	site.parameter = "cb";
	site.where = "parameter 'cb'";
	auto configured = resolver->resolve(site, {});
	CHECK_FOR("a configured contract states the context",
		  configured && *configured && (*configured)->context == Invocation::AnyThread &&
		      (*configured)->decided_by == RepresentationSource::Config);
	auto stated = resolver->resolve(site, *parse_callback_facts("invocation:calling_thread"));
	CHECK_FOR("an inline annotation wins over the configuration",
		  stated && *stated && (*stated)->context == Invocation::CallingThread &&
		      (*stated)->decided_by == RepresentationSource::Inline);
	site.declaration = "lib::h";
	auto unspecified = resolver->resolve(site, {});
	CHECK_FOR("an unspecified context is unknown, not calling-thread", unspecified && !*unspecified);
	site.declaration = "lib::g";
	site.parameter = "other";
	auto elsewhere = resolver->resolve(site, {});
	CHECK_FOR("a contract names its parameter", elsewhere && !*elsewhere);
	CHECK_FOR("contracts that matched no callable are reported",
		  resolver->unused().size() == 2 && mentions(resolver->unused()[0], "'lib::g'") &&
		      mentions(resolver->unused()[1], "'lib::nowhere'"));
}

TEST_CASE("ownership") {
	OwnershipSite site;
	site.declaration = "lib::f";
	site.instance = "t.h:1";
	site.handle = true;
	site.form = Form::LRef;
	site.native = Own::Borrowed;
	site.candidates = {{"a", true, 0}, {"n", false, 1}};
	auto resolver = OwnershipResolver::make({{"lib::f#return=parent:param:a"}, {}});
	CHECK_FOR("ownership facts load", resolver.has_value());
	auto plain = OwnershipResolver::make({});
	auto free = plain->resolve(site, {});
	CHECK_FOR("a free function's borrowed result has no known parent",
		  free && free->own == Own::Borrowed && free->parent == ParentKind::Unknown && !free->parent_stated);
	site.function = FunctionKind::Method;
	site.has_receiver = true;
	auto member = plain->resolve(site, {});
	CHECK_FOR("a member's borrowed result borrows its receiver",
		  member && member->parent == ParentKind::Self && member->parent_stated);
	auto bare = OwnershipResolver::make({{}, {}, RuleProfile::None});
	auto unknown = bare->resolve(site, {});
	CHECK_FOR("with no profile a member's result borrows from nothing in particular",
		  unknown && unknown->parent == ParentKind::Unknown && !unknown->parent_stated);
	site.form = Form::Value;
	site.native = Own::Owned;
	auto owned = plain->resolve(site, {});
	CHECK_FOR("a result by value is owned and has no parent to find", owned && owned->own == Own::Owned);
	site.form = Form::LRef;
	site.native = Own::Borrowed;
	site.function = FunctionKind::Free;
	site.has_receiver = false;
	auto named = resolver->resolve(site, {});
	CHECK_FOR("a configured fact names a borrowed handle parameter",
		  named && named->parent == ParentKind::Param && named->parent_param == 0);
	auto stronger = resolver->resolve(site, *parse_ownership_facts("parent:static"));
	CHECK_FOR("a directive wins over a configured fact", stronger && stronger->parent == ParentKind::Static);
	CHECK_FOR("a parent must be a borrowed handle parameter",
		  !plain->resolve(site, *parse_ownership_facts("parent:param:n")).has_value());
	CHECK_FOR("self needs a receiver", !plain->resolve(site, *parse_ownership_facts("parent:self")).has_value());
	CHECK_FOR("a reference cannot be taken over",
		  !plain->resolve(site, *parse_ownership_facts("ownership:owned")).has_value());
	site.form = Form::Pointer;
	auto taken = plain->resolve(site, *parse_ownership_facts("ownership:owned"));
	CHECK_FOR("a raw pointer to a class can be taken over", taken && taken->own == Own::Owned);
	site.handle = false;
	CHECK_FOR("a stated parent applies to a handle result",
		  !plain->resolve(site, *parse_ownership_facts("parent:static")).has_value());
	auto ruled = OwnershipResolver::make({{},
					      {"mine/static: resolved.ownership == 'borrowed' and "
					       "not result.handle => parent:static"}});

	CHECK_FOR("a project rule can set the parent from the resolved ownership",
		  ruled && ruled->resolve(site, {}) && ruled->resolve(site, {})->parent == ParentKind::Static);
	CHECK_FOR("a rule cannot set a fact from its own resolution",
		  !OwnershipResolver::make({{}, {"loop: resolved.parent == 'self' => parent:static"}}).has_value());
}

TEST_CASE("parameter contract") {
	DirectionSite site;
	site.declaration = "lib::f";
	site.instance = "t.h:1";
	site.parameter = "x";
	site.where = "parameter 'x'";
	site.kind = DirectionKind::Value;
	site.form = Form::LRef;
	site.writable = true;
	site.output_slot = true;
	auto plain = DirectionResolver::make({}, {});
	auto inout = plain->resolve(site, {});
	CHECK_FOR("a writable slot the body may read goes in and comes back",
		  inout && inout->direction == Dir::InOut && inout->stated_by.empty());
	site.written_first = true;
	auto output = plain->resolve(site, {});
	CHECK_FOR("a slot the body assigns first is an output", output && output->direction == Dir::Out);
	site.buffer = true;
	auto buffer = plain->resolve(site, {});
	CHECK_FOR("a buffer is never only an output", buffer && buffer->direction == Dir::InOut);
	site.buffer = false;
	auto stated = plain->resolve(site, *parse_direction_facts("direction:in"));
	CHECK_FOR("a stated direction wins over the evidence", stated && stated->direction == Dir::In);
	site.output_slot = false;
	CHECK_FOR("an output needs a slot the call can fill",
		  mentions(plain->resolve(site, *parse_direction_facts("direction:out")).error_or(""),
			   "also read by the callee"));
	site.writable = false;
	site.written_first = false;
	auto read = plain->resolve(site, {});
	CHECK_FOR("a read-only parameter is an input", read && read->direction == Dir::In);
	CHECK_FOR("a read-only parameter cannot come back",
		  mentions(plain->resolve(site, *parse_direction_facts("direction:inout")).error_or(""), "read-only"));
	site.kind = DirectionKind::Span;
	site.writable = true;
	CHECK_FOR(
	    "a span's changes come back",
	    mentions(plain->resolve(site, *parse_direction_facts("direction:in")).error_or(""), "updated values"));
	auto ruled = DirectionResolver::make({}, {"mine/ns: param.writable => direction:in"});
	site.kind = DirectionKind::Value;
	auto by_rule = ruled->resolve(site, {});
	CHECK_FOR("a project rule beats the conventions and is named",
		  by_rule && by_rule->direction == Dir::In && by_rule->stated_by == "rule mine/ns");
	auto bare = DirectionResolver::make({}, {}, RuleProfile::None);
	site.kind = DirectionKind::Value;
	site.writable = true;
	site.output_slot = true;
	CHECK_FOR("with no profile a writable slot needs a stated direction",
		  mentions(bare->resolve(site, {}).error_or(""), "missing direction fact"));
	auto given = bare->resolve(site, *parse_direction_facts("direction:out"));
	CHECK_FOR("and a stated one is enough", given && given->direction == Dir::Out);
	auto bare_consume = ConsumeResolver::make({}, {}, RuleProfile::None);
	ConsumeSite pointer_arg;
	pointer_arg.declaration = "lib::g";
	pointer_arg.parameter = "t";
	pointer_arg.where = "parameter 't'";
	pointer_arg.form = Form::Pointer;
	CHECK_FOR("with no profile a class pointer needs a stated nullability",
		  mentions(bare_consume->resolve(pointer_arg, {}).error_or(""), "missing consume fact 'nullable'"));
	pointer_arg.form = Form::LRef;
	CHECK_FOR("but a reference needs nothing: the type settles it",
		  bare_consume->resolve(pointer_arg, {}).has_value());
	ConsumeSite arg;
	arg.declaration = "lib::g";
	arg.parameter = "t";
	arg.where = "parameter 't'";
	arg.form = Form::Pointer;
	auto consume = ConsumeResolver::make({}, {});
	auto pointer = consume->resolve(arg, {});
	CHECK_FOR("a class pointer is borrowed and may be null",
		  pointer && pointer->own == Own::Borrowed && pointer->nullable && pointer->writable);
	auto never = consume->resolve(arg, {std::nullopt, false, std::nullopt});
	CHECK_FOR("a directive can say it is never null", never && !never->nullable);
	arg.form = Form::LRef;
	CHECK_FOR("a reference cannot be made nullable",
		  mentions(consume->resolve(arg, {std::nullopt, true, std::nullopt}).error_or(""), "never null"));
	arg.form = Form::Value;
	arg.copyable = true;
	auto copied = consume->resolve(arg, {});
	CHECK_FOR("a class by value is owned by the callee", copied && copied->own == Own::Owned);
	CHECK_FOR("ownership can restate the type but not change it",
		  consume->resolve(arg, {Own::Owned, std::nullopt, std::nullopt}).has_value() &&
		      !consume->resolve(arg, {Own::Shared, std::nullopt, std::nullopt}).has_value());
	arg.form = Form::ConstPointer;
	CHECK_FOR("const-ness settles mutability",
		  mentions(consume->resolve(arg, {std::nullopt, std::nullopt, true}).error_or(""),
			   "const-ness settles mutability"));
	ExceptionSite fn;
	fn.declaration = "lib::h";
	auto exceptions = ExceptionResolver::make({"lib::h#function=reporting:status"}, {});
	auto status = exceptions->status_only(fn, {});
	CHECK_FOR("a configured fact selects status reporting",
		  status && status->status_only && status->stated_by == "config fact");
	fn.declaration = "lib::other";
	auto translated = exceptions->status_only(fn, {});
	CHECK_FOR("exceptions are translated by default", translated && !translated->status_only);
	CHECK_FOR("an unknown reporting mode is refused",
		  !ExceptionResolver::make({"lib::h#function=reporting:never"}, {}).has_value());
}

static PointerSite site_of(const char *declaration) {
	PointerSite s;
	s.declaration = declaration;
	s.instance = "t.h:1";
	s.parameter = "p";
	s.where = "parameter 'p'";
	s.parameters = {"p", "n"};
	s.self_index = 0;
	s.top_level_parameter = true;
	s.pointee_const = true;
	return s;
}

static std::string why_not(PointerContractResolver &rules, const PointerSite &site, const char *inline_facts = "") {
	auto resolved = rules.resolve_pointer(site, *parse_pointer_facts(inline_facts));
	return resolved ? "" : resolved.error();
}

TEST_CASE("rules") {
	CHECK_FOR("a rule needs =>",
		  !PointerContractResolver::make({{}, {"no-arrow: param.const"}, RuleProfile::Modern}).has_value());
	CHECK_FOR("there is no field for a parameter's name",
		  !PointerContractResolver::make({{}, {"r: param.name == 'n' => extent:one"}, RuleProfile::Modern})
		       .has_value());
	CHECK_FOR("nor for a function's name",
		  !PointerContractResolver::make({{}, {"r: function.name == 'f' => extent:one"}, RuleProfile::Modern})
		       .has_value());
	CHECK_FOR(
	    "a value must be one the field has",
	    !PointerContractResolver::make({{}, {"r: function.kind == 'banana' => extent:one"}, RuleProfile::Modern})
		 .has_value());
	CHECK_FOR("a boolean is not compared",
		  !PointerContractResolver::make({{}, {"r: param.const == 'true' => extent:one"}, RuleProfile::Modern})
		       .has_value());
	CHECK_FOR("a rule must state a fact",
		  !PointerContractResolver::make({{}, {"r: param.const => "}, RuleProfile::Modern}).has_value());
	auto modern = PointerContractResolver::make({});
	CHECK_FOR("the modern profile loads", modern.has_value());
	PointerSite free_function = site_of("t::f");
	CHECK_FOR("a free function's pointer is one object, bound for the call",
		  why_not(*modern, free_function).empty());
	free_function.next_is_integer = true;
	CHECK_FOR("a pointer followed by an integer type is a candidate buffer: the "
		  "extent stays open",
		  why_not(*modern, free_function).find("missing pointer fact 'extent'") != std::string::npos);
	PointerSite method = site_of("t::C::m");
	method.function = FunctionClass::Method;
	method.has_object = true;
	CHECK_FOR("a method with no visible body is not assumed to leave the pointer "
		  "alone",
		  why_not(*modern, method).find("missing pointer fact 'lifetime'") != std::string::npos);
	method.evidence.body_visible = true;
	method.evidence.only_read = true;
	CHECK_FOR("a visible body that only reads it proves a call-scoped lifetime", why_not(*modern, method).empty());
	method.evidence = {};
	method.evidence.stored_into_member = true;
	auto stored = modern->resolve_pointer(method, {});
	CHECK_FOR("a body that stores it in a member is evidence for object lifetime",
		  stored && stored->lifetime == Lifetime::Object &&
		      stored->decided_by == RepresentationSource::Inferred);
	method.evidence = {};
	method.evidence.captured = Lifetime::Program;
	stored = modern->resolve_pointer(method, {});
	CHECK_FOR("lifetime_capture_by(global) is program lifetime", stored && stored->lifetime == Lifetime::Program);
	PointerSite escaping = site_of("t::g");
	escaping.evidence.body_visible = true;
	escaping.evidence.escapes = true;
	CHECK_FOR("a free function whose body passes the pointer on is not assumed "
		  "call-scoped",
		  why_not(*modern, escaping).find("missing pointer fact 'lifetime'") != std::string::npos);
	PointerSite nonnull = site_of("t::h");
	nonnull.evidence.nonnull = true;
	auto nn = modern->resolve_pointer(nonnull, {});
	CHECK_FOR("_Nonnull makes it non-null", nn && !nn->nullable);
	PointerSite nested = site_of("t::k");
	nested.pointee_const = false;
	nested.nested = true;
	nested.top_level_parameter = false;
	CHECK_FOR("aliasing is never conventional",
		  why_not(*modern, nested).find("missing pointer fact 'alias'") != std::string::npos);
	auto none = PointerContractResolver::make({{}, {}, RuleProfile::None});
	CHECK_FOR("with no profile nothing is assumed",
		  why_not(*none, site_of("t::f")).find("missing pointer fact 'extent'") != std::string::npos);
	PointerSite plain_reference = site_of("t::reference");
	plain_reference.reference = true;
	auto deleted = PointerContractResolver::make({{}, {"-modern/reference-call-scoped"}, RuleProfile::Modern});
	CHECK_FOR("-NAME deletes a built-in rule",
		  deleted &&
		      why_not(*deleted, plain_reference).find("missing pointer fact 'lifetime'") != std::string::npos);
	auto replaced = PointerContractResolver::make(
	    {{}, {"modern/reference-call-scoped: param.form == 'reference' => lifetime:program"}, RuleProfile::Modern});
	auto changed = replaced ? replaced->resolve_pointer(plain_reference, {}) : std::unexpected(replaced.error());
	CHECK_FOR("a rule with a built-in's name replaces it",
		  changed && changed->lifetime == Lifetime::Program &&
		      mentions(changed->why, "modern/reference-call-scoped"));
	CHECK_FOR("a replacement that answered a site is not reported", replaced && replaced->unused().empty());
	auto idle = PointerContractResolver::make(
	    {{}, {"modern/reference-call-scoped: param.form == 'reference' => lifetime:program"}, RuleProfile::Modern});
	CHECK_FOR("a replacement is a project rule, so it is reported when it answers nothing",
		  idle && idle->unused().size() == 1);
	auto missing = PointerContractResolver::make({{}, {"-no-such-rule"}, RuleProfile::Modern});
	CHECK_FOR("deleting an unknown rule is an error",
		  !missing &&
		      missing.error().find("no built-in pointer rule named 'no-such-rule'") != std::string::npos);
	CHECK_FOR("there is nothing to delete under the none profile",
		  !PointerContractResolver::make({{}, {"-modern/reference-call-scoped"}, RuleProfile::None}));
	PointerSite reference_site = site_of("t::reference");
	reference_site.reference = true;
	auto raw_reference = modern->resolve_pointer(reference_site, {});
	CHECK_FOR("modern records which rule sets the reference lifetime",
		  raw_reference && raw_reference->lifetime == Lifetime::Call &&
		      mentions(raw_reference->why, "modern/reference-call-scoped"));
	CHECK_FOR("none requires an explicit lifetime for references",
		  mentions(why_not(*none, reference_site), "missing pointer fact 'lifetime'"));
	CHECK_FOR("none requires nullability for single-value pointers",
		  mentions(why_not(*none, site_of("t::single"), "extent:one,lifetime:call"),
			   "missing pointer fact 'nullable'"));
	reference_site.pointee_const = false;
	CHECK_FOR("none requires mutability when the type permits writes",
		  mentions(why_not(*none, reference_site, "lifetime:call"), "missing pointer fact 'writable'"));
	auto dependent = PointerContractResolver::make(
	    {{}, {"mine/non-null: resolved.extent == 'one' => nullable:false"}, RuleProfile::Modern});
	auto single = dependent->resolve_pointer(site_of("t::single"), {});
	CHECK_FOR("a project rule can use the resolved extent and override the nullability default",
		  single && !single->nullable && mentions(single->why, "mine/non-null"));
	auto project = PointerContractResolver::make({{},
						      {"mine/buffers: param.form == 'pointer' => extent:3",
						       "mine/exact: declaration == 't::f' and param.form == "
						       "'pointer' => extent:one"},
						      RuleProfile::Modern});

	CHECK_FOR("project rules load", project.has_value());
	auto exact = project->resolve_pointer(site_of("t::f"), {});
	CHECK_FOR("the more specific project rule wins, and is attributed to the "
		  "configuration",
		  exact && exact->extent == ExtentKind::One && exact->decided_by == RepresentationSource::Config);
	auto broad = project->resolve_pointer(site_of("t::other"), {});
	CHECK_FOR("a project rule beats the profile", broad && broad->extent == ExtentKind::Count && broad->count == 3);
	auto tie = PointerContractResolver::make(
	    {{}, {"a: param.const => extent:one", "b: param.const => extent:2"}, RuleProfile::None});
	CHECK_FOR("equally specific rules that disagree are an error naming the question",
		  tie && why_not(*tie, site_of("t::f")).find("equally specific and disagree") != std::string::npos);
	auto scoped = PointerContractResolver::make(
	    {{}, {"ns: in_namespace('lib::detail') => extent:one,nullable:true,lifetime:call"}, RuleProfile::None});
	PointerSite in_scope = site_of("t::f");
	in_scope.scope = {"lib", "detail", "deeper"};
	CHECK_FOR("in_namespace matches whole segments", scoped && scoped->resolve_pointer(in_scope, {}).has_value());
	PointerSite out_of_scope = site_of("t::f");
	out_of_scope.scope = {"lib", "details"};
	CHECK_FOR("and not a prefix of a segment", scoped && !scoped->resolve_pointer(out_of_scope, {}).has_value());
	auto precedence = PointerContractResolver::make(
	    {{"t::f#p=extent:2,lifetime:call"}, {"r: param.const => extent:one"}, RuleProfile::None});
	auto stated = precedence->resolve_pointer(site_of("t::f"), *parse_pointer_facts("extent:4"));
	CHECK_FOR("inline beats config beats rules",
		  stated && stated->count == 4 && stated->decided_by == RepresentationSource::Inline);
	CHECK_FOR("a rule shadowed by a stronger source is reported as answering nothing",
		  precedence->unused().size() == 1);
	auto unused = PointerContractResolver::make(
	    {{"t::nowhere#p=extent:one"}, {"idle: param.form == 'reference' => nullable:true"}, RuleProfile::None});
	CHECK_FOR("a contract and a project rule that matched nothing are reported",
		  unused && unused->unused().size() == 2);
	PointerSite handle = site_of("t::C::C");
	handle.pointee = PointeeClass::Class;
	handle.function = FunctionClass::Ctor;
	handle.has_object = true;
	handle.top_level_parameter = false;
	auto kept = modern->resolve_handle(handle, *parse_pointer_facts("lifetime:object"));
	CHECK_FOR("a constructor can keep a class pointer's object alive", kept && kept->lifetime == Lifetime::Object);
	handle.evidence.stored_into_member = true;
	kept = modern->resolve_handle(handle, {});
	CHECK_FOR("and a body that stores it says so",
		  kept && kept->lifetime == Lifetime::Object &&
		      kept->reason.find("stores it in a member") != std::string::npos);
	handle.evidence = {};
	CHECK_FOR("a constructor with no visible body is not assumed to leave it alone",
		  !modern->resolve_handle(handle, {}).has_value());
	handle.has_object = false;
	handle.function = FunctionClass::Free;
	auto forever = modern->resolve_handle(handle, *parse_pointer_facts("lifetime:program"));
	CHECK_FOR("a free function can keep it for the program", forever && forever->lifetime == Lifetime::Program);
	CHECK_FOR("but object lifetime needs an object",
		  !modern->resolve_handle(handle, *parse_pointer_facts("lifetime:object")).has_value());
	CHECK_FOR("a class pointer has no extent",
		  !modern->resolve_handle(handle, *parse_pointer_facts("extent:3,lifetime:call")).has_value());
	handle.reference = true;
	auto reference = modern->resolve_handle(handle, {});
	CHECK_FOR("a class reference is bound for the call", reference && reference->lifetime == Lifetime::Call);
	CHECK_FOR("a class reference needs a lifetime when defaults are disabled",
		  !none->resolve_handle(handle, {}).has_value());
	handle.function = FunctionClass::Ctor;
	handle.has_object = true;
	handle.evidence.stored_into_member = true;
	reference = modern->resolve_handle(handle, {});
	CHECK_FOR("a reference copied into a member is not kept", reference && reference->lifetime == Lifetime::Call);
	handle.evidence.stored_by_address = true;
	reference = modern->resolve_handle(handle, {});
	CHECK_FOR("a reference bound to a reference member is kept",
		  reference && reference->lifetime == Lifetime::Object);
	Model m;
	const int pointee = m.add_type(Kind::Scalar, "float", Dtype::F32);
	const int pointer = m.add_type(Kind::Pointer, "const float *", Dtype::I32, {pointee});
	m.e.types[static_cast<size_t>(pointer)].indirection = {};
	const int vec = m.add_type(Kind::Array, "std::vector<const float *>", Dtype::I32, {pointer});
	m.function("take", {}, {Model::use(vec)}, m.unit, "t.h", 7);
	auto asked = PointerContractResolver::make({});
	CHECK_FOR("a pointer nobody asked about fails the audit", !asked->audit(m.e).has_value());
	const auto failure = asked->audit(m.e);
	CHECK_FOR("and the audit names the declaration and the path",
		  !failure && failure.error().find("take") != std::string::npos &&
		      failure.error().find("elem") != std::string::npos);
	asked->note_fixed(m.e.functions.back().qualified_name(), "t.h:7", m.e.functions.back().params[0].name, "elem");
	CHECK_FOR("a recorded site passes", asked->audit(m.e).has_value());
}

TEST_CASE("directive") {
	using Source = RepresentationSource;
	const auto rename = [](const std::string &name) { return Directive{DirectiveKey::Rename, "", name}; };
	struct Test {
		std::string inline_name;
		std::string selector, value;
		std::string second_selector, second_value;
		std::string effective;
		Source by;
	};

	const Test cases[] = {
	    {"local", "", "", "", "", "local", Source::Inline},
	    {"local", "demo::*", "broad", "", "", "local", Source::Inline},
	    {"local", "demo::?un", "one", "demo::r?n", "two", "local", Source::Inline},
	    {"local", "demo::run", "exact", "demo::*", "broad", "exact", Source::Config},
	    {"", "demo::*", "broad", "demo::r?n", "specific", "specific", Source::Config},
	    {"", "demo::?un", "one", "demo::r?n", "two", "", Source::Config},
	    {"", "demo::?un", "one", "demo::r?n", "one", "one", Source::Config},
	    {"", "demo::?un", "one", "elsewhere::*", "unused", "one", Source::Config},
	};

	for (const Test &test : cases) {
		std::vector<Directive> inlines;
		std::vector<DirectiveRule> rules;
		if (!test.inline_name.empty()) {
			inlines.push_back(rename(test.inline_name));
		}

		if (!test.selector.empty()) {
			rules.push_back({test.selector, {rename(test.value)}, "first rule"});
		}

		if (!test.second_selector.empty()) {
			rules.push_back({test.second_selector, {rename(test.second_value)}, "second rule"});
		}

		for (int order = 0; order < 2; ++order) {
			const auto actual = resolve_directives("demo::run", inlines, rules);
			if (test.effective.empty()) {
				CHECK_FOR("equal-specificity rules conflict, with both sources",
					  !actual && actual.error().contains("first rule") &&
					      actual.error().contains("second rule"));
			} else {
				const DirectiveSite site{DirectiveKey::Rename, ""};
				CHECK_FOR("directive specificity and source precedence",
					  actual && actual->contains(site) &&
					      actual->at(site).value == test.effective &&
					      actual->at(site).by == test.by);
			}

			std::ranges::reverse(rules);
		}
	}

	auto result =
	    resolve_directives("f", {*parse_directive("nullable.return=false"), *parse_directive("nullable=true")}, {});
	CHECK_FOR("result aliases denote the same site",
		  !result && result.error().contains("conflicting xport nullable"));
}

TEST_CASE("container handle siblings") {
	Model m;
	const int vector = m.add_type(Kind::Array, "std::vector<double>", Dtype::I32, {m.f64});
	m.e.types.back().container = "vector";
	m.function("scale", {}, {Model::use(vector, Form::LRef)}, m.unit).params[0].dir = Dir::InOut;
	m.function("sum", {}, {Model::use(vector, Form::ConstLRef)}, m.f64);
	const int nested = m.add_type(Kind::Array, "std::vector<std::vector<double>>", Dtype::I32, {vector});
	m.e.types.back().container = "vector";
	const int pointer = m.add_type(Kind::Pointer, "std::vector<std::vector<double>> *", Dtype::I32, {nested});
	m.e.types.back().indirection.writable = true;
	m.function("fill", {}, {Model::use(pointer)}, m.unit).params[0].dir = Dir::InOut;
	const int entry = m.add_type(Kind::Tuple, "std::pair<double, double>", Dtype::I32, {m.f64, m.f64});
	m.e.types.back().pair = true;
	const int map = m.add_type(Kind::Accessor, "std::map<double, double>", Dtype::I32, {entry});
	m.e.types.back().container = "map";
	m.e.types.back().shape = "map";
	m.function("tally", {}, {Model::use(map, Form::LRef)}, m.unit).params[0].dir = Dir::InOut;
	add_container_handles(m.e);

	std::vector<std::string> names;
	for (const Function &f : m.e.functions) {
		names.push_back(f.qualified_name());
	}

	CHECK(names == std::vector<std::string>{"scale", "sum", "fill", "tally", "vector_f64::new",
						"vector_f64::values", "vector_f64::assign", "scale_ref",
						"vector_vector_f64::new", "vector_vector_f64::values",
						"vector_vector_f64::assign", "fill_ref", "map_f64_f64::new",
						"map_f64_f64::values", "map_f64_f64::assign", "tally_ref"});

	const Parameter &handle = m.e.functions[7].params[0];
	CHECK(m.e.types[static_cast<size_t>(handle.use.type)].kind == Kind::Class);
	CHECK(handle.use.access.writable);
	CHECK(handle.dir == Dir::In);
}
