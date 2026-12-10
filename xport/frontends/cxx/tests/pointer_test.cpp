#include "support.hpp"

using namespace xport;
using namespace xport::test;

namespace {

const Indirection &pointee(const Selection &s, const TypeUse &use) {
	const Type &type = type_of(s, use);
	if (type.kind == Kind::Array) {
		return s.model.types.at(static_cast<size_t>(type.args.at(0))).indirection;
	}

	return type.indirection;
}

} // namespace

TEST_SUITE_BEGIN("pointer");

TEST_CASE("pointer annotations set extent, access and lifetime") {
	const Selection s = load(header("pointers.h"), "p");

	const Indirection &one = pointee(s, parameter(s, "p::read_one", "x").use);
	CHECK(one.extent == ExtentKind::One);
	CHECK(one.nullable);
	CHECK_FALSE(one.writable);
	CHECK(one.lifetime == Lifetime::Call);

	CHECK(parameter(s, "p::update_one", "x").dir == Dir::InOut);
	CHECK(parameter(s, "p::scale_counted", "xs").dir == Dir::InOut);

	const Indirection &fixed = pointee(s, parameter(s, "p::sum_fixed", "xs").use);
	CHECK(fixed.extent == ExtentKind::Count);
	CHECK(fixed.count == 3);
	CHECK_FALSE(fixed.nullable);

	const Indirection &counted = pointee(s, parameter(s, "p::sum_counted", "xs").use);
	CHECK(counted.extent == ExtentKind::FromParam);
	CHECK(counted.param == 1);
	CHECK(pointee(s, parameter(s, "p::length_nul", "bytes").use).extent == ExtentKind::NulTerminated);
	CHECK(contains(parameter(s, "p::bump_all", "xs").use.why, "returned as updated values"));
	CHECK_FALSE(pointee(s, parameter(s, "p::sum_all", "xs").use).writable);

	const TypeUse &visit = parameter(s, "p::each", "visit").use;
	CHECK(contains(visit.why, "a nullable callable, retained if the provider copies it"));
	const int visited = type_of(s, visit).args.back(); // args[0] is the return type
	CHECK(contains(s.model.types.at(static_cast<size_t>(visited)).indirection.why,
		       "provider storage is copied when read"));
	CHECK(contains(type_of(s, function(s, "p::peek").ret).indirection.why, "provider storage is copied when read"));
	CHECK(contains(parameter(s, "p::references_are_calls", "x").use.why, "const T& to a value type"));
	CHECK(pointee(s, parameter(s, "p::Store::new", "values").use).lifetime == Lifetime::Object);
	CHECK(pointee(s, parameter(s, "p::Store::adopt", "value").use).lifetime == Lifetime::Object);
}

TEST_CASE("fill in missing pointer facts from rules and function bodies") {
	const Selection s = load(header("pointers.h"), "p");

	struct Row {
		const char *name, *parameter, *reason;
	};

	for (const Row &row :
	     {Row{"p::conv_free", "x", "extent from rule modern/pointer-is-one-object"},
	      {"p::conv_free", "x", "lifetime from rule modern/free-call-scoped"},
	      {"p::Evidence::new", "p", "lifetime from evidence: the body stores it in a member"},
	      {"p::Evidence::read", "p", "lifetime from rule modern/body-proves-call"},
	      {"p::Evidence::keep_chosen", "p", "lifetime from evidence: the body stores it in a member"},
	      {"p::Evidence::keep_element", "p", "lifetime from evidence: the body stores it in a member"},
	      {"p::Evidence::keep_pointee", "p", "lifetime from evidence: the body stores it in a member"},
	      {"p::Evidence::accumulate", "p", "lifetime from rule modern/body-proves-call"},
	      {"p::Slot::fill", "p", "lifetime from rule modern/body-proves-call"},
	      {"p::Slot::total", "values", "lifetime from rule modern/body-proves-call"},
	      {"p::Evidence::captured", "p", "lifetime from evidence: lifetime_capture_by(this)"},
	      {"p::nonnull_one", "x", "nullable from evidence: the nonnull attribute"}}) {
		INFO(row.name);
		CHECK_FOR(row.reason, contains(pointee(s, parameter(s, row.name, row.parameter).use).why, row.reason));
	}

	CHECK_FALSE(pointee(s, parameter(s, "p::nonnull_one", "x").use).nullable);
}

TEST_CASE("lifetimes for pointers and references to classes") {
	const Selection s = load(header("pointers.h"), "p");

	struct Row {
		const char *name;
		Lifetime lifetime;
		const char *reason;
	};

	for (const Row &row :
	     {Row{"p::handle_ref", Lifetime::Call, "lifetime from rule modern/reference-call-scoped"},
	      {"p::handle_ptr_free", Lifetime::Call, "lifetime from rule modern/free-call-scoped"},
	      {"p::Holder::hold_stated", Lifetime::Call, "(stated)"},
	      {"p::Holder::hold_retained", Lifetime::Object, "the receiver keeps the argument's handle alive"},
	      {"p::Observer::new", Lifetime::Object, "lifetime from evidence: the body stores it in a member"},
	      {"p::handle_forever", Lifetime::Program, "kept alive forever"},
	      {"p::RefKeeper::new", Lifetime::Object, "lifetime from evidence: the body stores it in a member"},
	      {"p::Copier::new", Lifetime::Call, "lifetime from rule modern/reference-call-scoped"}}) {
		INFO(row.name);
		const TypeUse &use = parameter(s, row.name, "h").use;
		CHECK(use.lifetime == row.lifetime);
		CHECK_FOR(use.why, contains(use.why, row.reason));
	}

	CHECK(parameter(s, "p::handle_ptr_free", "h").use.access.nullable);
	CHECK(parameter(s, "p::handle_ptr_free", "h").use.access.writable);
	CHECK_FALSE(parameter(s, "p::handle_ref", "h").use.access.nullable);
	CHECK_FALSE(parameter(s, "p::Copier::new", "h").use.access.writable);
}

TEST_CASE("skip functions with missing or contradictory pointer facts") {
	const Selection s = load(header("pointers.h"), "p");

	struct Row {
		const char *name, *reason;
	};

	const Row rows[] = {
	    {"p::handle_free_object", "lifetime:object needs a receiver or constructed object"},
	    {"p::no_extent", "missing pointer fact 'extent'"},
	    {"p::nested_no_alias", "missing pointer fact 'alias'"},
	    {"p::nested_alias_identity", "alias:identity is not supported yet"},
	    {"p::free_object", "lifetime:object needs a receiver or constructed object"},
	    {"p::retained_write", "a writable pointer cannot outlive the call"},
	    {"p::bad_extent_param", "extent:param:missing must name another parameter"},
	    {"p::callable_result_call", "lifetime:call is not possible"},
	    {"p::result_writable", "needs write-through"},
	    {"p::Sink::feed", "missing pointer fact 'lifetime'"},
	    {"p::Holder::hold", "missing pointer fact 'lifetime'"},
	    {"p::Evidence::pass_on", "missing pointer fact 'lifetime'"},
	    {"p::Evidence::unknown", "missing pointer fact 'lifetime'"},
	    {"p::Evidence::pass_element", "missing pointer fact 'lifetime'"},
	};

	for (const Row &row : rows) {
		INFO(row.name);
		CHECK_FOR(skipped(s, row.name), contains(skipped(s, row.name), row.reason));
		CHECK(find(s, row.name) == nullptr);
	}

	CHECK(reported(s) == std::size(rows));
}

TEST_CASE("pointer facts and rules from config") {
	const Selection stated = load(header("pointers.h"), "p", [](Options &o) {
		o.pointer_facts = {"p::no_extent#x=extent:one,lifetime:call", "p::read_one#x=lifetime:program",
				   "p::nowhere#x=extent:one"};
	});

	const Indirection &supplied = pointee(stated, parameter(stated, "p::no_extent", "x").use);
	CHECK(supplied.decided_by == RepresentationSource::Config);
	// annotation beats config
	CHECK(pointee(stated, parameter(stated, "p::read_one", "x").use).lifetime == Lifetime::Call);
	CHECK(warned(stated, "pointer fact for 'p::nowhere' parameter 'x' matched no pointer"));

	const Selection ruled = load(header("pointers.h"), "p", [](Options &o) {
		o.pointer_rules = {
		    "mine/const-methods: in_namespace('p') and function.kind == 'method' and param.const "
		    "and param.pointee != 'class' => lifetime:call",
		    "mine/idle: param.form == 'reference' and param.nested => nullable:true"};
	});

	CHECK(contains(pointee(ruled, parameter(ruled, "p::Sink::feed", "x").use).why,
		       "lifetime from rule mine/const-methods"));
	CHECK(warned(ruled, "pointer rule 'mine/idle' answered no question"));

	CHECK(contains(refusal(header("pointers.h"), "p",
			       [](Options &o) { o.pointer_rules = {"bad: param.name == 'n' => extent:one"}; }),
		       "unknown field 'param.name'"));
}
