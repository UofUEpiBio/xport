#include "emission/export_emit.hpp"
#include "emission/plan.hpp"
#include "support.hpp"

using namespace xport;
using namespace xport::test;

namespace {

std::string emit(const Scratch &scratch, const std::string &input, const std::string &library,
		 const Configure &configure = {}) {
	const Options options = options_for(header(input), library, configure);
	const auto s = parse(options);
	REQUIRE(s);
	const auto plan = make_plan(options, *s);
	REQUIRE(plan);
	for (const TarEntry &entry : export_files(*plan)) {
		const std::filesystem::path path = scratch.path(entry.path);
		std::filesystem::create_directories(path.parent_path());
		scratch.write(entry.path, entry.contents);
	}

	for (const auto &file : std::filesystem::recursive_directory_iterator(scratch.path())) {
		if (file.path().extension() == ".cpp") {
			return file.path().string();
		}
	}

	FAIL("the export shim didn't include a .cpp file");
	return "";
}

Output compile(const Scratch &scratch, const std::string &source, const std::string &flags) {
	const std::string llvm = XPORT_TEST_LLVM;
	std::string command = quoted(llvm + "/bin/clang++") + " " + flags +
			      " -fsyntax-only -Wall -Wextra -Werror -nostdinc++ -isystem " +
			      quoted(llvm + "/include/c++/v1");
#if defined(__APPLE__)
	command += " -isysroot \"${SDKROOT:-$(xcrun --show-sdk-path)}\"";
#endif
	for (const std::string &directory : {std::filesystem::path(source).parent_path().string(),
					     std::string(XPORT_TEST_ABI), std::string(XPORT_TEST_RUNTIME)}) {
		command += " -I" + quoted(directory);
	}

	// -iquote, because features.h among the test headers would shadow glibc's <features.h>.
	command += " -iquote " + quoted(XPORT_TEST_HEADERS);
	return run(scratch, command + " " + quoted(source));
}

// The trace writer and the libcbor headers it needs.
std::string trace_includes() {
	std::string out;
	for (const char *directory : {XPORT_TEST_TRACE, XPORT_TEST_TRACE_TAGS, XPORT_TEST_CBOR_SOURCE,
				      XPORT_TEST_CBOR_BUILD, XPORT_TEST_CBOR_EXPORT}) {
		out += " -isystem " + quoted(directory);
	}

	return out;
}

} // namespace

TEST_SUITE_BEGIN("export");

TEST_CASE("generated export shims compile as C99, C++17 and C++23") {
	struct Library {
		const char *input, *name;
	};

	for (const Library &library :
	     {Library{"toy.h", "toy"}, Library{"features.h", "features"}, Library{"infer.h", "infer"},
	      Library{"pointers.h", "p"}, Library{"adapted.hpp", "adapted"}}) {
		INFO(library.input);
		const Scratch scratch;
		// Every declaration there exercises an adapter, so one that is skipped is a hole in this test.
		if (std::string_view(library.name) == "adapted") {
			const auto parsed = parse(options_for(header(library.input), library.name, {}));
			REQUIRE(parsed);
			for (const auto &skipped : parsed->model.skipped) {
				CHECK_FOR(skipped.qualified_name + ": " + skipped.reason, skipped.quiet);
			}
		}

		const std::string source = emit(scratch, library.input, library.name);

		const std::filesystem::path directory = std::filesystem::path(source).parent_path();
		const std::string c_source = scratch.write("h.c", "#include \"xp_" + std::string(library.name) +
								      ".h\"\nint main(void) { return 0; }\n");
		const Output c = run(scratch, "cc -std=c99 -pedantic -Wall -Wextra -Werror -fsyntax-only -I" +
						  quoted(directory.string()) + " -I" + quoted(XPORT_TEST_ABI) + " " +
						  quoted(c_source));
		CHECK_FOR(c.err, c.ok);

		for (const char *standard : {"-std=c++17", "-std=c++23"}) {
			const Output cxx = compile(scratch, source, standard);
			CHECK_FOR(cxx.err, cxx.ok);
		}

		const Output traced = compile(scratch, source, "-std=c++17 -DXT_TRACE" + trace_includes());
		CHECK_FOR(traced.err, traced.ok);
	}
}

TEST_CASE("only rtti exception names need RTTI") {
	for (const ExceptionNames mode : {ExceptionNames::Hardcoded, ExceptionNames::PreferHardcoded,
					  ExceptionNames::PreferRtti, ExceptionNames::Rtti}) {
		INFO("mode " << static_cast<int>(mode));
		const Scratch scratch;
		const std::string source =
		    emit(scratch, "features.h", "features", [&](Options &o) { o.exception_names = mode; });

		const Output with_rtti = compile(scratch, source, "-std=c++17");
		CHECK_FOR(with_rtti.err, with_rtti.ok);
		const Output without = compile(scratch, source, "-std=c++17 -fno-rtti");
		if (mode == ExceptionNames::Rtti) {
			CHECK_FALSE(without.ok);
			CHECK_FOR(without.err, contains(without.err, "needs an export shim compiled with RTTI"));
		} else {
			CHECK_FOR(without.err, without.ok);
		}
	}
}
