#include "support.hpp"

using namespace xport;
using namespace xport::test;

TEST_SUITE_BEGIN("ownership");

TEST_CASE("methods borrow from self, free functions from unknown") {
	const Selection s = load(header("ownership.h"), "o");
	CHECK(warned(s, "o::global_node: returns a borrowed handle with no known lifetime"));
	CHECK(function(s, "o::Owner::first").ret.access.parent == ParentKind::Self);
	CHECK(function(s, "o::Owner::take").ret.access.own == Own::Borrowed);
	CHECK(function(s, "o::Owner::take").ret.access.nullable);
	CHECK(function(s, "o::global_node").ret.access.parent == ParentKind::Unknown);
	CHECK(function(s, "o::pick").ret.access.parent == ParentKind::Unknown);
}

TEST_CASE("config overrides default ownership") {
	const Selection s = load(header("ownership.h"), "o", [](Options &o) {
		o.ownership_facts = {"o::global_node#return=parent:static", "o::pick#return=parent:param:a",
				     "o::Owner::take#return=ownership:owned", "o::nowhere#return=parent:static"};
		o.ownership_rules = {"mine/idle: function.kind == 'setter' => parent:static"};
	});

	CHECK(function(s, "o::Owner::first").ret.access.parent == ParentKind::Self);
	CHECK(function(s, "o::Owner::take").ret.access.own == Own::Owned);
	CHECK(function(s, "o::global_node").ret.access.parent == ParentKind::Static);
	CHECK(function(s, "o::pick").ret.access.parent == ParentKind::Param);
	CHECK(function(s, "o::pick").ret.access.parent_param == 0);
	CHECK_FALSE(warned(s, "no known lifetime"));
	CHECK(warned(s, "ownership fact for 'o::nowhere' parameter 'return' matched no ownership"));
	CHECK(warned(s, "ownership rule 'mine/idle' answered no question"));
}

TEST_CASE("error on ownership that contradicts the signature") {
	struct Row {
		const char *fact, *name, *reason;
	};

	for (const Row &row :
	     {Row{"o::global_node#return=parent:self", "o::global_node", "parent:self needs a member function"},
	      {"o::Owner::first#return=ownership:owned", "o::Owner::first",
	       "ownership:owned contradicts the result type, which is borrowed"}}) {
		INFO(row.fact);
		const std::string why =
		    refusal(header("ownership.h"), "o", [&](Options &o) { o.ownership_facts = {row.fact}; }, row.name);
		CHECK_FOR(why, contains(why, row.reason));
	}
}
