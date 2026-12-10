#include "support.hpp"

using namespace xport;
using namespace xport::test;

namespace {

void state_invocations(Options &options) {
	options.callback_facts = {"cb::each_configured#visit=invocation:any_thread",
				  "cb::each_later#visit=invocation:calling_thread",
				  "cb::nowhere#visit=invocation:any_thread"};
}

} // namespace

TEST_SUITE_BEGIN("callback");

TEST_CASE("get callback invocation from annotations or config") {
	const Selection s = load(header("callbacks.h"), "cb", state_invocations);
	const auto &later = parameter(s, "cb::each_later", "visit").use.invocation;
	REQUIRE(later);
	CHECK(later->context == Invocation::AnyThread);
	CHECK(later->decided_by == RepresentationSource::Inline);
	const auto &configured = parameter(s, "cb::each_configured", "visit").use.invocation;
	REQUIRE(configured);
	CHECK(configured->context == Invocation::AnyThread);
	CHECK(configured->decided_by == RepresentationSource::Config);
	CHECK(warned(s, "callback fact for 'cb::nowhere' parameter 'visit' matched no callback"));

	const auto &now = parameter(s, "cb::each_now", "visit").use.invocation;
	REQUIRE(now);
	CHECK(now->context == Invocation::CallingThread);
	CHECK(now->decided_by == RepresentationSource::Inline);
	CHECK_FALSE(parameter(s, "cb::each_unspecified", "visit").use.invocation);
}

TEST_CASE("error on an unknown invocation value") {
	const std::string why = refusal(header("callbacks.h"), "cb", [](Options &o) {
		o.callback_facts = {"cb::each_configured#visit=invocation:sometimes"};
	});

	CHECK_FOR(why,
		  contains(why, "callback fact 'invocation' is 'sometimes', expected calling_thread or any_thread"));
}
