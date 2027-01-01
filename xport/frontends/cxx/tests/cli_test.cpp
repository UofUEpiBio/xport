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
	return "gen -l r --set library.name=" + library + " --set input.header=" + quoted(input) +
	       " --set frontend.exe=" + quoted(XPORT_TEST_FRONTEND);
}

} // namespace

TEST_SUITE_BEGIN("cli");

TEST_CASE("driver requires an explicit backend") {
	const Scratch scratch;
	const std::string settings = " --set library.name=toy --set input.header=" + quoted(header("toy.h"));
	for (const char *command : {"gen", "config"}) {
		const Output refused = driver(scratch, command + settings);
		CHECK_FALSE(refused.ok);
		CHECK(contains(refused.err, "backend.name is required"));
		CHECK(refused.out.empty());
	}
	for (const char *selection : {"--set backend.name=julia", "--lang julia", "-l julia"}) {
		const Output configured = driver(scratch, "config" + settings + " " + selection);
		CHECK_FOR(configured.err, configured.ok);
		CHECK(contains(configured.out, "backend.name = \"julia\"  # command line"));
	}
	const std::string config = scratch.write("backend.toml", "[backend]\nname = \"r\"\n");
	const Output overridden = driver(scratch, "config --config " + quoted(config) + settings + " -l julia");
	CHECK_FOR(overridden.err, overridden.ok);
	CHECK(contains(overridden.out, "backend.name = \"julia\"  # command line"));
	const Output set = driver(scratch, "config" + settings + " --lang julia --set backend.name=dot");
	CHECK_FOR(set.err, set.ok);
	CHECK(contains(set.out, "backend.name = \"dot\"  # command line"));
	const Output invalid = driver(scratch, "config" + settings + " -l python");
	CHECK_FALSE(invalid.ok);
	CHECK(contains(invalid.err, "expected one of r, julia, dot"));
}

TEST_CASE("Julia uses native overloads and packages its runtime separately") {
	const Scratch scratch;
	const std::string input = scratch.write("julia_overloads.hpp", R"cpp(
#include <vector>
#include <xport.h>
namespace api {
inline int choose(int x) { return 1; }
inline int choose(double x) { return 2; }
inline int width(int x) { return 1; }
inline int width(long long x) { return 2; }
inline int sequence(const std::vector<int>& x) { return 1; }
inline int sequence(const std::vector<double>& x) { return 2; }
class Item {
public:
	Item(int x) {}
	Item(double x) {}
	int choose(int x) const { return 1; }
	int choose(double x) const { return 2; }
};
class Derived : public Item {
public:
	Derived(int x) : Item(x) {}
};
inline int object(const Item& x) { return 1; }
inline int object(const Derived& x) { return 2; }
struct XPORT_ANNO("xport:representation=value") Point { int x; };
struct XPORT_ANNO("xport:representation=value") Range { int low; int high; };
inline int record(Point x) { return 1; }
inline int record(Range x) { return 2; }
}
)cpp");
	const std::string command = "gen -l julia --set library.name=toy --set input.header=" + quoted(input) +
				    " --set frontend.exe=" + quoted(XPORT_TEST_FRONTEND);
	const Output generated = driver(scratch, command);
	REQUIRE(generated.ok);
	scratch.write("julia.tar", generated.out);
	REQUIRE(run(scratch, "tar -xf " + quoted(scratch.path("julia.tar")) + " -C " + quoted(scratch.path())).ok);
	const std::string wrappers = scratch.read("julia/src/toy.jl");
	CHECK(contains(wrappers, "include(\"../../runtime/import/xport_julia.jl\")"));
	CHECK(contains(wrappers, "function api_choose(x::Union{Signed,Unsigned}; kwargs...)"));
	CHECK(contains(wrappers, "function api_choose(x::AbstractFloat; kwargs...)"));
	CHECK(contains(wrappers, "function api_width(x::Int32; kwargs...)"));
	CHECK(contains(wrappers, "function api_width(x::Int64; kwargs...)"));
	CHECK(contains(wrappers, "function api_sequence(x::AbstractArray{<:Union{Signed,Unsigned}}; kwargs...)"));
	CHECK(contains(wrappers, "function api_sequence(x::AbstractArray{<:AbstractFloat}; kwargs...)"));
	CHECK(contains(wrappers, "function api_Item(x::Union{Signed,Unsigned}; kwargs...)"));
	CHECK(contains(wrappers, "function api_Item(x::AbstractFloat; kwargs...)"));
	CHECK(contains(wrappers, "(self::api_Item, x::Union{Signed,Unsigned}; kwargs...)"));
	CHECK(contains(wrappers, "(self::api_Item, x::AbstractFloat; kwargs...)"));
	CHECK(contains(wrappers, "function api_object(x::Union{api_Item,api_Derived}; kwargs...)"));
	CHECK(contains(wrappers, "function api_object(x::api_Derived; kwargs...)"));
	CHECK(contains(wrappers, "function api_record(x::NamedTuple{(:x,)}; kwargs...)"));
	CHECK(contains(wrappers, "function api_record(x::NamedTuple{(:low, :high)}; kwargs...)"));
	CHECK_FALSE(contains(wrappers, "dispatch_overload"));
	CHECK_FALSE(contains(scratch.read("julia/src/toy_shim.c"), "xp_jl_score_"));
	CHECK(std::filesystem::exists(scratch.path("runtime/import/xport_julia.jl")));
	CHECK(std::filesystem::exists(scratch.path("runtime/import/xport_julia.h")));
	CHECK_FALSE(std::filesystem::exists(scratch.path("julia/src/xport_julia.jl")));

	const Output renamed =
	    driver(scratch, command + " --set output.import_dir=generated/jl --set output.runtime_dir=shared/rt"
				      " --set backend.julia.value_classes=struct");
	REQUIRE(renamed.ok);
	scratch.write("renamed.tar", renamed.out);
	REQUIRE(run(scratch, "tar -xf " + quoted(scratch.path("renamed.tar")) + " -C " + quoted(scratch.path())).ok);
	CHECK(
	    contains(scratch.read("generated/jl/src/toy.jl"), "include(\"../../../shared/rt/import/xport_julia.jl\")"));
	CHECK(std::filesystem::exists(scratch.path("shared/rt/import/xport_julia.jl")));
	CHECK(contains(scratch.read("generated/jl/src/toy.jl"), "function api_record(x::api_Point; kwargs...)"));
	CHECK(contains(scratch.read("generated/jl/src/toy.jl"), "function api_record(x::api_Range; kwargs...)"));
}

TEST_CASE("Julia keeps value-based resolution for indistinguishable overloads") {
	const Scratch scratch;
	const std::string input = scratch.write("julia_enums.hpp", R"cpp(
enum class First { one };
enum class Second { two };
inline int choose(First x) { return 1; }
inline int choose(Second x) { return 2; }
inline int choose(double x) { return 3; }
)cpp");
	const Output generated =
	    driver(scratch, "gen -l julia --set library.name=toy --set input.header=" + quoted(input) +
				" --set frontend.exe=" + quoted(XPORT_TEST_FRONTEND));
	CHECK_FOR(generated.err, generated.ok);
	REQUIRE(generated.ok);
	scratch.write("julia.tar", generated.out);
	REQUIRE(run(scratch, "tar -xf " + quoted(scratch.path("julia.tar")) + " -C " + quoted(scratch.path())).ok);
	const std::string wrappers = scratch.read("julia/src/toy.jl");
	CHECK(contains(wrappers, "function choose(x::Union{Union{Signed,Unsigned},AbstractFloat}; kwargs...)"));
	CHECK(contains(wrappers, "XportRuntime.dispatch_overload"));
	CHECK(contains(wrappers, "xp_jl_score_enum_First"));
	CHECK(contains(wrappers, "xp_jl_score_enum_Second"));
	CHECK_FALSE(contains(wrappers, "xp_jl_score_f64"));
}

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

	const std::string config = scratch.write(
	    "strict_enum.toml",
	    "[backend]\nname = \"r\"\n[library]\nname = \"strict\"\n[input]\nheader = \"strict_enum.hpp\"\n"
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
