#ifndef XPORT_TESTS_SUPPORT_HPP
#define XPORT_TESTS_SUPPORT_HPP

#include <cstdio>
#include <cstdlib>
#include <filesystem>
#include <fstream>
#include <functional>
#include <iterator>
#include <string>
#include <unistd.h>

#include "api/select.hpp"
#include "ast/extract.hpp"
#include "check.hpp"
#include "config/options.hpp"

namespace xport::test {

using Configure = std::function<void(Options &)>;

inline std::string header(const std::string &name) { return std::string(XPORT_TEST_HEADERS) + "/" + name; }

inline bool contains(const std::string &text, const std::string &part) { return text.find(part) != std::string::npos; }

class Scratch {
	std::filesystem::path path_;

public:
	Scratch() {
		std::string pattern = (std::filesystem::temp_directory_path() / "xport-test.XXXXXX").string();
		REQUIRE(mkdtemp(pattern.data()) != nullptr);
		path_ = pattern;
	}

	Scratch(const Scratch &) = delete;
	Scratch &operator=(const Scratch &) = delete;
	~Scratch() { std::filesystem::remove_all(path_); }

	std::string path(const std::string &name = "") const { return (path_ / name).string(); }

	std::string write(const std::string &name, const std::string &contents) const {
		std::ofstream(path(name), std::ios::binary) << contents;
		return path(name);
	}

	std::string read(const std::string &name) const {
		std::ifstream file(path(name), std::ios::binary);
		return {std::istreambuf_iterator<char>(file), std::istreambuf_iterator<char>()};
	}
};

inline Options options_for(const std::string &path, const std::string &library, const Configure &configure = {}) {
	Options options;
	options.input = path;
	options.library = library;
	apply_header_defaults(options);
	if (configure) {
		configure(options);
	}

	return options;
}

inline std::expected<Selection, std::string> parse(const Options &options) {
	auto extraction = ast::extract(options);
	if (!extraction) {
		return std::unexpected(extraction.error());
	}

	return select(options, std::move(*extraction));
}

inline Selection load(const std::string &path, const std::string &library, const Configure &configure = {}) {
	auto selection = parse(options_for(path, library, configure));
	if (!selection) {
		FAIL(path << ": " << selection.error());
	}

	return std::move(*selection);
}

inline const Function *find(const Selection &s, const std::string &name) {
	for (const Function &f : s.model.functions) {
		if (f.qualified_name() == name) {
			return &f;
		}
	}

	return nullptr;
}

inline const Function &function(const Selection &s, const std::string &name) {
	const Function *f = find(s, name);
	INFO("no function " << name);
	REQUIRE(f != nullptr);
	return *f;
}

inline const Parameter &parameter(const Selection &s, const std::string &name, const std::string &parameter_name) {
	for (const Parameter &p : function(s, name).params) {
		if (p.name == parameter_name) {
			return p;
		}
	}

	FAIL(name << " has no parameter " << parameter_name);
	std::abort();
}

inline const Type &type_of(const Selection &s, const TypeUse &use) {
	return s.model.types.at(static_cast<size_t>(use.type));
}

inline std::string skipped(const Selection &s, const std::string &name) {
	std::string reasons;
	for (const Skipped &k : s.model.skipped) {
		if (!k.quiet && k.qualified_name == name) {
			reasons += k.reason + "\n";
		}
	}

	return reasons;
}

struct Attempt {
	std::expected<Selection, std::string> selection;
	std::string diagnostics;
};

inline Attempt attempt(const std::string &path, const std::string &library, const Configure &configure) {
	const Scratch scratch;
	std::fflush(stderr);
	const int original = dup(STDERR_FILENO);
	std::FILE *capture = std::fopen(scratch.path("stderr").c_str(), "w");
	REQUIRE(original >= 0);
	REQUIRE(capture != nullptr);
	dup2(fileno(capture), STDERR_FILENO);
	auto selection = parse(options_for(path, library, configure));
	std::fflush(stderr);
	dup2(original, STDERR_FILENO);
	close(original);
	std::fclose(capture);
	return {std::move(selection), scratch.read("stderr")};
}

inline std::string refusal(const std::string &path, const std::string &library, const Configure &configure,
			   const std::string &name = "") {
	const Attempt a = attempt(path, library, configure);
	if (!a.selection) {
		return a.selection.error() + "\n" + a.diagnostics;
	}

	return skipped(*a.selection, name);
}

inline size_t reported(const Selection &s) {
	size_t count = s.model.warnings.size();
	for (const Skipped &k : s.model.skipped) {
		count += k.quiet ? 0 : 1;
	}

	return count;
}

inline bool warned(const Selection &s, const std::string &text) {
	for (const Warning &w : s.model.warnings) {
		if (contains(w.qualified_name + ": " + w.message, text)) {
			return true;
		}
	}

	return false;
}

inline std::string quoted(const std::string &word) {
	std::string out = "'";
	for (const char c : word) {
		out += c == '\'' ? std::string("'\\''") : std::string(1, c);
	}

	return out + "'";
}

struct Output {
	bool ok;
	std::string out, err;
};

inline Output run(const Scratch &scratch, const std::string &command) {
	const std::string line =
	    command + " > " + quoted(scratch.path("stdout")) + " 2> " + quoted(scratch.path("stderr"));
	const int status = std::system(line.c_str());
	return {status == 0, scratch.read("stdout"), scratch.read("stderr")};
}

} // namespace xport::test

#endif
