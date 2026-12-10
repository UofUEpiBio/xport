#include <algorithm>
#include <set>
#include <utility>
#include <vector>

#include "emission/plan.hpp"
#include "support.hpp"

using namespace xport;
using namespace xport::test;

TEST_SUITE_BEGIN("inference");

TEST_CASE("bind scalar functions with no warnings") {
	const Options options = options_for(header("toy.h"), "toy");
	const auto s = parse(options);
	REQUIRE(s);
	CHECK(reported(*s) == 0);
	const Function &add = function(*s, "toy::add");
	CHECK(add.where.line == 3);
	REQUIRE(add.params.size() == 2);
	CHECK(type_of(*s, add.params[0].use).dtype == Dtype::F64);
	CHECK(type_of(*s, add.ret).dtype == Dtype::F64);
	CHECK(type_of(*s, function(*s, "toy::count").ret).dtype == Dtype::I32);

	// hashes must match across platforms
	const auto plan = make_plan(options, *s);
	REQUIRE(plan);
	CHECK(std::ranges::find(plan->symbols, "xp_toy__toy_add__70838cde") != plan->symbols.end());
}

TEST_CASE("skip unsupported types and templates, ignore static and detail") {
	const Options options = options_for(header("mixed.h"), "mixed");
	const auto s = parse(options);
	REQUIRE(s);
	CHECK(reported(*s) == 3);
	CHECK(contains(skipped(*s, "lib::first"), "'char' is a character type"));
	CHECK(contains(skipped(*s, "lib::big"), "'long double' is not supported"));
	CHECK(contains(skipped(*s, "lib::twice"), "function template"));
	CHECK(find(*s, "lib::hidden") == nullptr);
	CHECK(find(*s, "lib::detail::impl") == nullptr);

	const Function &total = function(*s, "lib::total");
	CHECK(contains(total.where.doc, "Total of n things."));
	CHECK(type_of(*s, total.params[0].use).dtype == Dtype::U64);
	CHECK(type_of(*s, total.ret).dtype == Dtype::U64);
	CHECK(type_of(*s, parameter(*s, "lib::c_style", "b").use).dtype == Dtype::U8);
	CHECK(parameter(*s, "lib::bump", "counter").dir == Dir::InOut);
	CHECK(contains(parameter(*s, "lib::length", "s").use.why, "const T& to a value type"));
	CHECK(type_of(*s, parameter(*s, "lib::sum", "v").use).kind == Kind::Array);
	CHECK(function(*s, "lib::K::method").kind == FunctionKind::Method);

	const auto plan = make_plan(options, *s);
	REQUIRE(plan);
	std::set<std::string> overloads;
	for (size_t i = 0; i < s->model.functions.size(); i++) {
		if (s->model.functions[i].qualified_name() == "lib::over") {
			overloads.insert(plan->symbols[i]);
		}
	}

	CHECK(overloads.size() == 2);
}

TEST_CASE("infer ownership, nullability and direction for each parameter and result type") {
	const Selection s = load(header("infer.h"), "infer");
	CHECK(reported(s) == 2);
	CHECK(warned(s, "t::ret_const_ref: returns a borrowed handle with no known lifetime"));
	CHECK(warned(s, "t::ret_ptr: returns a borrowed handle with no known lifetime"));

	struct Row {
		const char *name;
		Own own;
		bool writable, nullable;
	};

	for (const Row &row : {Row{"by_value", Own::Owned, true, false},
			       {"by_const_ref", Own::Borrowed, false, false},
			       {"by_ref", Own::Borrowed, true, false},
			       {"by_const_ptr", Own::Borrowed, false, true},
			       {"by_ptr", Own::Borrowed, true, true},
			       {"take_unique", Own::Owned, true, true},
			       {"take_shared", Own::Shared, true, true},
			       {"take_weak", Own::Weak, true, false}}) {
		INFO(row.name);
		const Access &access = parameter(s, std::string("t::") + row.name, "k").use.access;
		CHECK(access.own == row.own);
		CHECK(access.writable == row.writable);
		CHECK(access.nullable == row.nullable);
	}

	for (const Row &row : {Row{"ret_value", Own::Owned, true, false},
			       {"ret_unique", Own::Owned, true, true},
			       {"ret_shared", Own::Shared, true, true},
			       {"ret_weak", Own::Weak, true, false},
			       {"ret_const_ref", Own::Borrowed, false, false},
			       {"ret_ptr", Own::Borrowed, true, true}}) {
		INFO(row.name);
		const Access &access = function(s, std::string("t::") + row.name).ret.access;
		CHECK(access.own == row.own);
		CHECK(access.writable == row.writable);
		CHECK(access.nullable == row.nullable);
	}

	CHECK(contains(parameter(s, "t::by_value", "k").use.why, "class by value: copied into the call"));
	CHECK(contains(parameter(s, "t::take_unique", "k").use.why, "ownership transfers to the provider"));

	struct Direction {
		const char *name, *parameter;
		Dir dir;
	};

	for (const Direction &row : {Direction{"text_in", "s", Dir::In},
				     {"text_const_ref", "s", Dir::In},
				     {"text_inout", "s", Dir::InOut},
				     {"text_out", "s", Dir::Out},
				     {"int_inout", "n", Dir::InOut},
				     {"int_read_first", "n", Dir::InOut},
				     {"int_pointer", "n", Dir::InOut},
				     {"int_pointer_out", "n", Dir::Out},
				     {"int_pointer_read_first", "n", Dir::InOut},
				     {"int_pointer_in", "n", Dir::In}}) {
		INFO(row.name);
		CHECK(parameter(s, std::string("t::") + row.name, row.parameter).dir == row.dir);
	}

	CHECK(function(s, "t::int_pointer_in").noexcept_declared);
	const Indirection &read = type_of(s, parameter(s, "t::int_pointer_in", "n").use).indirection;
	CHECK_FALSE(read.writable);
	CHECK(read.lifetime == Lifetime::Call);
	CHECK(contains(type_of(s, function(s, "t::int_pointer_result").ret).indirection.why,
		       "provider storage is copied when read"));
}

TEST_CASE("bind value types, enums, structs, exceptions and class members") {
	const Selection s = load(header("features.h"), "features");

	struct Result {
		const char *name;
		Kind kind;
	};

	for (const Result &row : {Result{"f::shout", Kind::String},
				  {"f::half", Kind::Optional},
				  {"f::pick", Kind::Variant},
				  {"f::split", Kind::Tuple},
				  {"f::two", Kind::Tuple}}) {
		INFO(row.name);
		CHECK(type_of(s, function(s, row.name).ret).kind == row.kind);
	}

	REQUIRE(s.model.enums.size() == 1);
	CHECK(s.model.enums[0].enumerators == std::vector<std::pair<std::string, int64_t>>{{"Red", 0}, {"Blue", 5}});
	std::set<std::pair<std::string, Kind>> record_fields;
	for (const StructDecl &record : s.model.structs) {
		for (const Field &field : record.fields) {
			const Kind kind = s.model.types.at(static_cast<size_t>(field.type)).kind;
			record_fields.insert({record.name + "." + field.name, kind});
		}
	}

	CHECK(record_fields == std::set<std::pair<std::string, Kind>>{{"Point.x", Kind::Scalar},
								      {"Point.y", Kind::Scalar},
								      {"Tagged.tag", Kind::String},
								      {"Tagged.rank", Kind::Optional},
								      {"Tagged.color", Kind::Enum},
								      {"Tagged.at", Kind::Struct}});
	CHECK(type_of(s, parameter(s, "f::next", "c").use).kind == Kind::Enum);
	CHECK(contains(parameter(s, "f::mid", "b").use.why, "const T& to a value type"));

	std::set<std::string> thrown;
	for (const Thrown &t : function(s, "f::fail").throws) {
		thrown.insert(t.name);
	}

	CHECK(thrown == std::set<std::string>{"f::Problem", "std::logic_error"});

	const auto counter = std::ranges::find(s.model.classes, "Counter", &ClassDecl::name);
	REQUIRE(counter != s.model.classes.end());
	CHECK(counter->copyable);
	CHECK(function(s, "f::Counter::new").kind == FunctionKind::Ctor);
	CHECK(function(s, "f::Counter::zero").kind == FunctionKind::Free);
	CHECK(function(s, "f::Counter::add").kind == FunctionKind::Method);
	CHECK_FALSE(function(s, "f::Counter::add").const_method);
	CHECK(function(s, "f::Counter::name").const_method);
	CHECK(function(s, "f::Counter::self").ret.access.parent == ParentKind::Self);
	CHECK(function(s, "f::Counter::name").ret.access.parent == ParentKind::Self);
	CHECK_FALSE(function(s, "f::Counter::name").ret.access.writable);

	std::multiset<std::pair<std::string, FunctionKind>> fields;
	for (const Function &f : s.model.functions) {
		if (f.kind == FunctionKind::Getter || f.kind == FunctionKind::Setter) {
			fields.insert({f.name, f.kind});
		}
	}

	CHECK(fields == std::multiset<std::pair<std::string, FunctionKind>>{{"count", FunctionKind::Getter},
									    {"count", FunctionKind::Setter},
									    {"label", FunctionKind::Getter},
									    {"label", FunctionKind::Setter}});

	const Access &made = function(s, "f::make").ret.access;
	CHECK(made.own == Own::Owned);
	CHECK(made.nullable);
}

TEST_CASE("parse stdlib headers, fail on broken ones") {
	CHECK(parse(options_for(header("stdlib.hpp"), "std")));
	CHECK_FALSE(parse(options_for(header("broken.hpp"), "broken")));
}
