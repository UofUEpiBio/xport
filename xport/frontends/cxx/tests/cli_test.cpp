#include "support.hpp"

using namespace xport::test;

namespace {

Output frontend(const Scratch &scratch, const std::string &arguments) {
	return run(scratch, quoted(XPORT_TEST_FRONTEND) + " " + arguments);
}

Output driver(const Scratch &scratch, const std::string &arguments) {
	INFO("xport.exe isn't built, run `dune build` first");
	REQUIRE(std::filesystem::exists(XPORT_TEST_DRIVER));
	return run(scratch, quoted(XPORT_TEST_DRIVER) + " " + arguments);
}

std::string generate(const std::string &library, const std::string &input) {
	return "gen --set library.name=" + library + " --set input.header=" + quoted(input) +
	       " --set frontend.exe=" + quoted(XPORT_TEST_FRONTEND);
}

} // namespace

TEST_SUITE_BEGIN("cli");

TEST_CASE("frontend errors on unknown arguments") {
	const Scratch scratch;
	CHECK(contains(frontend(scratch, "--help").out, "--gad-out"));

	const std::string gad = scratch.path("invalid.gad");
	const std::string base =
	    "--header " + quoted(header("toy.h")) + " --library toy --gad-out " + quoted(gad) + " ";
	for (const char *bad : {"--bad-frontend-option", "--profile sloppy"}) {
		INFO(bad);
		const Output refused = frontend(scratch, base + bad);
		CHECK_FALSE(refused.ok);
		CHECK(contains(refused.err, std::string(bad).substr(0, std::string(bad).find(' '))));
		CHECK_FALSE(std::filesystem::exists(gad));
	}
}

TEST_CASE("can't bind an enum that's too big, unless it's ignored") {
	const Scratch scratch;
	const std::string input =
	    scratch.write("strict_enum.hpp", "enum class Large : unsigned long long { value = ~0ULL };\n");
	const std::string gad = scratch.path("strict.gad");
	const Output refused =
	    frontend(scratch, "--header " + quoted(input) + " --library strict --gad-out " + quoted(gad));
	CHECK_FALSE(refused.ok);
	CHECK(contains(refused.err, "cannot bind Large: enum Large: enumerator value"));
	CHECK(refused.out.empty());
	CHECK_FALSE(std::filesystem::exists(gad));

	const std::string config =
	    scratch.write("strict_enum.toml", "[library]\nname = \"strict\"\n[input]\nheader = \"strict_enum.hpp\"\n"
					      "[[rule]]\nselect = \"Large\"\nset = { ignore = true }\n");
	const Output ignored =
	    driver(scratch, "gen --config " + quoted(config) + " --set frontend.exe=" + quoted(XPORT_TEST_FRONTEND));
	CHECK_FOR(ignored.err, ignored.ok);
}

TEST_CASE("R reserved method names need allow_partial") {
	const Scratch scratch;
	const std::string input =
	    scratch.write("strict_r.hpp", "class Layer {\npublic:\n\tint clone() const { return 1; }\n};\n");
	const Output refused = driver(scratch, generate("strict", input));
	CHECK_FALSE(refused.ok);
	CHECK(contains(refused.err, "skipped Layer::clone: clone is a name R6 reserves"));
	CHECK(refused.out.empty());

	const Output partial = driver(scratch, generate("strict", input) + " --set output.allow_partial=true");
	CHECK_FOR(partial.err, partial.ok);
	CHECK(contains(partial.err, "warning: r backend: skipped Layer::clone"));
}

TEST_CASE("pass driver settings through to the frontend") {
	const Scratch scratch;
	const std::string input = header("pointers.h");

	const Output open = driver(scratch, generate("p", input));
	CHECK_FALSE(open.ok);
	CHECK(contains(open.err, "p::Sink::feed"));

	const Output stated =
	    driver(scratch, generate("p", input) +
				" --set output.allow_partial=true --set output.emit_gad=true"
				" --set 'frontend.cxx.pointer_facts+=p::no_extent#x=extent:one,lifetime:call'");
	CHECK_FOR(stated.err, stated.ok);
	CHECK(contains(stated.err, "p::Sink::feed"));
	scratch.write("out.tar", stated.out);
	REQUIRE(run(scratch, "tar -xf " + quoted(scratch.path("out.tar")) + " -C " + quoted(scratch.path())).ok);
	const Output explained = driver(scratch, "explain --gad " + quoted(scratch.path("gad.cbor")) + " p::no_extent");
	CHECK(contains(explained.out, "(config: pointee writable"));

	const Output profile = driver(scratch, generate("p", input) + " --set frontend.cxx.profile=strict");
	CHECK_FALSE(profile.ok);
}

TEST_CASE("R can't take callbacks from other threads") {
	const Scratch scratch;
	const std::string command =
	    generate("cb", header("callbacks.h")) +
	    " --set 'frontend.cxx.callback_facts+=cb::each_configured#visit=invocation:any_thread'";

	const Output refused = driver(scratch, command);
	CHECK_FALSE(refused.ok);
	CHECK(contains(refused.err, "cb::each_later: parameter 'visit': the provider may call it from another thread "
				    "(stated by annotation)"));
	CHECK(contains(refused.err, "cb::each_configured: parameter 'visit': the provider may call it from another "
				    "thread (stated by config)"));
	CHECK(refused.out.empty());

	const Output partial = driver(scratch, command + " --set output.allow_partial=true");
	CHECK_FOR(partial.err, partial.ok);
	scratch.write("out.tar", partial.out);
	REQUIRE(run(scratch, "tar -xf " + quoted(scratch.path("out.tar")) + " -C " + quoted(scratch.path())).ok);
	const std::string wrappers = scratch.read("r/R/cb.R");
	CHECK(contains(wrappers, "each_now"));
	CHECK(contains(wrappers, "each_unspecified"));
	CHECK_FALSE(contains(wrappers, "each_later"));
	CHECK_FALSE(contains(wrappers, "each_configured"));
}

TEST_CASE("--header writes the GAD and export shim and warns about skips") {
	const Scratch scratch;
	const std::string gad = scratch.path("mixed.gad");
	const Output generated =
	    frontend(scratch, "--allow-partial --header " + quoted(header("mixed.h")) +
				  " --library mixed --exception-names rtti --gad-out " + quoted(gad) + " -- -DUNUSED");
	CHECK_FOR(generated.err, generated.ok);
	CHECK(contains(generated.err, "mixed.h:15: skipped lib::first"));
	CHECK(contains(generated.out, "xp_mixed.h"));
	CHECK(std::filesystem::file_size(gad) > 0);
}
