#include <regex>

#include "emission/gad_emit.hpp"
#include "emission/plan.hpp"
#include "gad.hpp"
#include "support.hpp"

using namespace xport;
using namespace xport::test;

namespace {

constexpr const char *record_header = R"(#include <xport.h>
namespace t {
struct XPORT_ANNO("xport:representation = identity") Record;
#ifdef XPORT_TEST_CONFLICT
struct XPORT_ANNO("xport:representation=value") Record;
#endif
struct Record { int value; };
}
)";

constexpr const char *directive_template = R"(#include <xport.h>
namespace d {
DIRECTIVE(rename=renamed)
DIRECTIVE(min.i=1)
DIRECTIVE(max.i=10)
inline int original(int i) { return i; }
DIRECTIVE(dir.x=out)
inline void put(int& x) { x = 1; }
IGNORE_ATTR
inline int hidden() { return 0; } IGNORE_COMMENT
RECORD_DIRECTIVE
struct RECORD_ATTR Thing {
	int value;
	static int count() { return 1; }
	int sum(int self, int self_arg) const { return self + self_arg; }
};
DIRECTIVE(parent=owner)
DIRECTIVE(nullable=false)
inline const Thing* borrow(const Thing& owner) { return &owner; }
}
)";

constexpr const char *redeclared_template = R"(namespace d {
DIRECTIVE(min.i=1)
int bounded(int i);
DIRECTIVE(max.i=10)
int bounded(int i);
inline int bounded(int i) { return i; }
}
)";

std::string replace(const std::string &text, const char *pattern, const char *with) {
	return std::regex_replace(text, std::regex(pattern), with);
}

std::string as_comments(std::string text) {
	text = replace(text, R"(DIRECTIVE\(([^)]*)\)\n)", "// xport: $1\n");
	text = replace(text, "RECORD_DIRECTIVE", "// xport: representation=identity");
	text = replace(text, "RECORD_ATTR ", " ");
	text = replace(text, "IGNORE_ATTR", "");
	return replace(text, "IGNORE_COMMENT", "// xport: ignore=true");
}

std::string as_attributes(std::string text) {
	text = replace(text, R"(DIRECTIVE\(([^)]*)\)\n)", "XPORT_ANNO(\"xport:$1\")\n");
	text = replace(text, "RECORD_DIRECTIVE", "");
	text = replace(text, "RECORD_ATTR", "XPORT_ANNO(\"xport:representation=identity\")");
	text = replace(text, "IGNORE_ATTR", "XPORT_ANNO(\"xport:ignore=true\")");
	return replace(text, "IGNORE_COMMENT", "");
}

std::string gad_of(const std::string &path, const std::string &library) {
	const Options options = options_for(path, library);
	const auto s = parse(options);
	REQUIRE(s);
	const auto plan = make_plan(options, *s);
	REQUIRE(plan);
	const auto gad = build_gad_cbor(*plan);
	REQUIRE(gad);
	return *gad;
}

} // namespace

TEST_SUITE_BEGIN("directive");

TEST_CASE("set record representation by annotation or config") {
	const Scratch scratch;
	const std::string path = scratch.write("record.h", record_header);

	const Selection annotated = load(path, "records");
	REQUIRE(annotated.model.classes.size() == 1);
	CHECK(annotated.model.classes[0].representation_source == RepresentationSource::Inline);

	const Selection configured = load(path, "records", [](Options &o) { o.value_types = {"t::Record"}; });
	REQUIRE(configured.model.structs.size() == 1);
	CHECK(configured.model.structs[0].representation_source == RepresentationSource::Config);

	const std::string why =
	    refusal(path, "records", [](Options &o) { o.flags = {"-DXPORT_TEST_CONFLICT"}; }, "t::Record");
	CHECK_FOR(why, contains(why, "conflicting xport representation directives"));
}

TEST_CASE("directives work the same as comments or attributes") {
	const Scratch scratch;
	const std::string path = scratch.path("directives.hpp");
	scratch.write("directives.hpp", as_comments(directive_template));
	const std::string from_comments = gad_of(path, "directives");
	scratch.write("directives.hpp", as_attributes(directive_template));
	const std::string from_attributes = gad_of(path, "directives");
	CHECK(from_comments == from_attributes);

	// the receiver already took `self`
	const auto graph = gad::Graph::of_cbor(from_attributes);
	REQUIRE(graph);
	std::vector<std::string> names;
	for (const auto class_id : (*graph)[graph->root()].classes) {
		for (const auto id : (*graph)[class_id].methods) {
			const gad::Function &f = (*graph)[id];
			if (f.name == "sum") {
				for (const auto &p : f.params) {
					names.push_back(p.name);
				}
			}
		}
	}

	CHECK(names == std::vector<std::string>{"self", "self_arg_", "self_arg"});
}

TEST_CASE("every redeclaration keeps its own comment directives") {
	const Scratch scratch;
	const std::string path = scratch.path("redeclared.hpp");
	scratch.write("redeclared.hpp", std::string("#include <xport.h>\n") + as_comments(redeclared_template));
	const std::string from_comments = gad_of(path, "redeclared");
	scratch.write("redeclared.hpp", std::string("#include <xport.h>\n") + as_attributes(redeclared_template));
	CHECK(from_comments == gad_of(path, "redeclared"));
}
