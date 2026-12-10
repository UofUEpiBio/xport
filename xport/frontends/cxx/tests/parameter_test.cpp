#include "support.hpp"

using namespace xport;
using namespace xport::test;

TEST_SUITE_BEGIN("parameter");

TEST_CASE("default direction, nullability and exceptions") {
	const Selection s = load(header("params.h"), "d");
	CHECK(parameter(s, "d::fill_first", "x").dir == Dir::Out);
	CHECK(parameter(s, "d::fill", "x").dir == Dir::InOut);
	CHECK(parameter(s, "d::take", "t").use.access.nullable);
	CHECK_FALSE(parameter(s, "d::take_ref", "t").use.access.nullable);
	CHECK_FALSE(function(s, "d::fail").status_only);
	CHECK(function(s, "d::Thing::new").noexcept_declared); // the implicit constructor
}

TEST_CASE("override direction, nullability and exceptions in config") {
	const Selection s = load(header("params.h"), "d", [](Options &o) {
		o.direction_facts = {"d::fill#x=direction:out", "d::nowhere#x=direction:in"};
		o.consume_rules = {"mine/nonnull: param.form == 'pointer' => nullable:false"};
		o.exception_facts = {"d::fail#function=reporting:status"};
	});

	CHECK(parameter(s, "d::fill_first", "x").dir == Dir::Out);
	CHECK(parameter(s, "d::fill", "x").dir == Dir::Out);
	CHECK(contains(parameter(s, "d::fill", "x").use.why, "direction from config fact"));
	CHECK_FALSE(parameter(s, "d::take", "t").use.access.nullable);
	CHECK(contains(parameter(s, "d::take", "t").use.why, "nullable from rule mine/nonnull"));
	CHECK(function(s, "d::fail").status_only);
	CHECK(contains(function(s, "d::fail").directive_reason, "reporting from config fact"));
	CHECK(warned(s, "direction fact for 'd::nowhere' parameter 'x' matched no direction"));
}

TEST_CASE("profile none needs every fact spelled out") {
	const std::string open =
	    refusal(header("params.h"), "d", [](Options &o) { o.profile = RuleProfile::None; }, "d::fill");
	CHECK_FOR(open, contains(open, "d::fill: parameter 'x': missing direction fact"));

	const Selection stated = load(header("params.h"), "d", [](Options &o) {
		o.profile = RuleProfile::None;
		o.direction_facts = {"d::fill#x=direction:inout", "d::fill_first#x=direction:out"};
		o.consume_facts = {"d::take#t=nullable:true"};
	});

	CHECK(find(stated, "d::fill") != nullptr);
	CHECK(find(stated, "d::fill_first") != nullptr);
}

TEST_CASE("error on parameter facts that can't work") {
	struct Row {
		Configure configure;
		const char *name, *reason;
	};

	const Row rows[] = {
	    {[](Options &o) { o.consume_rules = {"-modern/pointer-like-argument-nullable"}; }, "d::take",
	     "missing consume fact 'nullable'"},
	    {[](Options &o) { o.consume_rules = {"-modern/no-such-rule"}; }, "",
	     "no built-in consume rule named 'modern/no-such-rule'"},
	    {[](Options &o) { o.direction_facts = {"d::read#x=direction:out"}; }, "d::read",
	     "direction:out needs a parameter the callee can write, but this one is read-only"},
	    {[](Options &o) { o.consume_facts = {"d::take_ref#t=nullable:true"}; }, "d::take_ref",
	     "nullable:true contradicts the parameter type"},
	    {[](Options &o) { o.exception_facts = {"d::fail#function=reporting:sometimes"}; }, "d::fail",
	     "exception fact 'reporting' is 'sometimes', expected exceptions or status"},
	};

	for (const Row &row : rows) {
		const std::string why = refusal(header("params.h"), "d", row.configure, row.name);
		INFO(row.reason);
		CHECK_FOR(why, contains(why, row.reason));
	}
}
