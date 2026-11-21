#include <cstdio>
#include <string>

#include "toy.hpp"
#include "trees.hpp"

static int failures = 0;

static void
check(bool ok, const char *what)
{
    if (!ok) {
        fprintf(stderr, "FAILED: %s\n", what);
        failures++;
    }
}

template <class G>
static std::string
first_problem(const gdecl::Value &doc)
{
    auto g = G::of_value(doc);
    return g ? "ok" : g.error().front();
}

static gdecl::Value
str(const char *s)
{
    return gdecl::Value { std::string(s) };
}
static gdecl::Value
num(int64_t i)
{
    return gdecl::Value { i };
}
static gdecl::Value
arr(gdecl::Array items)
{
    return gdecl::Value { std::move(items) };
}

static toy::Meta
meta()
{
    return toy::Meta { std::string("n"), 1.5, gdecl::Bytes { std::string("\x00\xff", 2) }, { 3, "p" },
        { 1, true } };
}

static void
toy_round_trip()
{
    using namespace toy;
    Builder b;
    auto [api, api_t] = b.declare_api();
    auto [a, a_t] = b.declare_class();
    auto [c, c_t] = b.declare_class();
    auto [f, f_t] = b.declare_func();
    auto [g, g_t] = b.declare_func();
    b.define_class(std::move(a_t), Class { "A", {}, { f }, meta() });
    b.define_class(std::move(c_t), Class { "B", { a }, { g }, meta() });
    const Shape strided { Shape::Strided { { Dim { Dim::Fixed { 3 } }, Dim { Dim::Dynamic {} } }, 0 } };
    b.define_func(std::move(f_t), Func { "f", a, c, strided, 1 });
    b.define_func(std::move(g_t), Func { "g", c, std::nullopt, Shape { Shape::Accessor { f } }, 2 });
    b.define_api(std::move(api_t), Api { { a, c }, { f, g } });
    const auto bytes = b.finish_cbor(api);
    check(bytes.has_value(), "toy builds");
    if (!bytes) {
        return;
    }

    auto graph = Graph::of_cbor(*bytes);
    check(graph.has_value(), "toy reads back");
    if (!graph) {
        for (const std::string &e : graph.error()) {
            fprintf(stderr, "  %s\n", e.c_str());
        }

        return;
    }

    const Api &root = (*graph)[graph->root()];
    check(root.classes.size() == 2 && root.funcs.size() == 2, "root lists");
    const Class &first = (*graph)[root.classes[0]];
    const Class &second = (*graph)[root.classes[1]];
    check(first.name == "A" && second.name == "B" && first.meta == meta(), "class bodies");
    check((*graph)[second.bases.at(0)].name == "A", "a ref follows to its node");
    const Func &func = (*graph)[root.funcs[0]];
    check((*graph)[func.owner].name == "A" && func.ret && (*graph)[*func.ret].name == "B" && func.shape == strided,
        "func body, option of ref, nested sum");
    check((*graph)[root.funcs[1]].shape.v.index() == 1 && !(*graph)[root.funcs[1]].ret,
        "accessor shape, empty option");
    check(graph->all_class().size() == 2 && graph->all_func().size() == 2 && graph->all_api().size() == 1,
        "all_<node> lists");
    // the cycle through methods/owner is fine: only `bases` is acyclic
    check((*graph)[(*graph)[root.funcs[0]].owner].methods.at(0) == root.funcs[0], "cyclic refs resolve");
}

static void
toy_errors()
{
    using namespace toy;
    const gdecl::Value m = [] {
        gdecl::Canon c;
        return to_value(c, meta());
    }();
    auto cls = [&](const char *name, gdecl::Array bases) {
        return arr({ num(0), str(name), arr(std::move(bases)), arr({}), m });
    };
    auto doc = [&](gdecl::Value root, gdecl::Array nodes) {
        return arr({ str("Toy"), std::move(root), arr(std::move(nodes)) });
    };
    const gdecl::Value api = arr({ num(2), arr({ num(0) }), arr({}) });
    check(first_problem<Graph>(doc(num(1), { cls("A", {}), api })) == "ok", "a hand-built document reads");
    check(first_problem<Graph>(arr({ str("Other"), num(1), arr({}) })) ==
        "document: schema is \"Other\", expected \"Toy\"",
        "schema name");
    check(first_problem<Graph>(num(1)) == "document: expected (schema root nodes)", "document shape");
    check(first_problem<Graph>(doc(num(0), { arr({ num(9) }) })) ==
        "node[0]: type tag 9 out of range (3 node types)",
        "node type tag");
    check(first_problem<Graph>(doc(num(5), { cls("A", {}), api })) == "root: ref 5 out of range (2 nodes)",
        "root out of range");
    check(first_problem<Graph>(doc(num(0), { cls("A", {}), api })) == "root: ref 0 is a Class, expected a Api",
        "root of the wrong type");
    check(first_problem<Graph>(doc(num(1), { cls("A", { num(1) }), api })) ==
        "Class#0.bases[0]: ref 1 is a Api, expected a Class",
        "a ref to the wrong node type");
    check(first_problem<Graph>(doc(num(1), { arr({ num(0), str("A") }), api })) ==
        "Class#0: expected 4 fields, found 1",
        "node arity");
    check(first_problem<Graph>(doc(num(1), { arr({ num(0), num(7), arr({}), arr({}), m }), api })) ==
        "Class#0.name: expected String, found int",
        "scalar kind");
    check(first_problem<Graph>(doc(num(1), { cls("A", { num(0) }), api })) == "Class#0: cycle through field bases",
        "acyclic is checked on reading");
    gdecl::Value bad_meta = m;
    std::get<gdecl::Array>(bad_meta.v)[4] = arr(
        { str("x"), gdecl::Value { true } }); // Pair Int Bool with a string for the Int
    check(first_problem<Graph>(doc(num(1), { arr({ num(0), str("A"), arr({}), arr({}), bad_meta }), api })) ==
        "Class#0.meta.pair.first: expected Int, found string",
        "path through nested data");
    auto both = Graph::of_value(doc(num(2), { arr({ num(0) }), arr({ num(0) }), api }));
    check(!both && both.error().size() == 2, "every bad node is reported once");
    check(first_problem<Graph>(doc(num(1),
          { cls("A", {}), api, arr({ num(1), str("f"), num(0), num(0), arr({ num(7) }), num(1) }) })) != "ok",
        "a bad constructor tag is reported");
}

static void
trees_round_trip()
{
    using namespace trees;
    Tree leaf { Tree::Leaf {} };
    Tree branch { Tree::Branch { leaf, Tree { Tree::Branch { leaf, leaf } } } };
    Tree tagged { Tree::Tagged { Pair<gdecl::Box<Tree>, int64_t> { branch, 7 } } };
    Chain chain { 2, Chain { 1, std::nullopt } };
    Bag bag { { Bag { {} }, Bag { { Bag { {} } } } } };
    const Forest forest { tagged, chain, bag, Color::Green, { Color::Red, Color::Blue } };
    Builder b;
    auto [r, r_t] = b.declare_forest();
    b.define_forest(std::move(r_t), forest);
    auto graph = Graph::of_cbor(b.finish_cbor(r).value_or(""));
    check(graph.has_value(), "trees read back");
    if (graph) {
        check((*graph)[graph->root()] == forest,
            "recursive data, Box, enum class and a parametric type round trip");
    }

    auto doc = b.finish(r);
    check(doc.has_value(), "trees document");
    if (doc) {
        std::get<gdecl::Array>(std::get<gdecl::Array>(std::get<gdecl::Array>(doc->v)[2].v)[0].v)[4] = arr(
            { num(5) });
        check(first_problem<Graph>(*doc) == "Forest#0.color: tag 5 out of range for Color (3 constructors)",
            "a bad enum value");
    }
}

int
main()
{
    toy_round_trip();
    toy_errors();
    trees_round_trip();
    if (failures == 0) {
        printf("ok: gdecl cxx reader\n");
    }

    return failures == 0 ? 0 : 1;
}
