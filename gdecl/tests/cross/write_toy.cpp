#include <cmath>
#include <cstdio>
#include <unordered_set>

#include "toy.hpp"

using namespace toy;

static Meta
meta()
{
    return Meta { std::string("n"), 1.5, gdecl::Bytes { std::string("\x00\xff", 2) }, { 3, "p" }, { 1, true } };
}

static int
check(bool ok, const char *what)
{
    if (!ok) {
        fprintf(stderr, "FAILED: %s\n", what);
    }

    return ok ? 0 : 1;
}

int
main()
{
    Builder b;
    auto [api, api_t] = b.declare_api();
    auto [a, a_t] = b.declare_class();
    auto [c, c_t] = b.declare_class();
    auto [f, f_t] = b.declare_func();
    auto [g, g_t] = b.declare_func();
    b.define_class(std::move(a_t), Class { "A", {}, { f }, meta() });
    b.define_class(std::move(c_t), Class { "B", { a }, { g }, meta() });
    b.define_func(std::move(f_t),
        Func { "f", a, c, Shape { Shape::Strided { { Dim { Dim::Fixed { 3 } }, Dim { Dim::Dynamic {} } }, 0 } },
        1 });
    b.define_func(std::move(g_t), Func { "g", c, std::nullopt, Shape { Shape::Accessor { f } }, 2 });
    b.define_api(std::move(api_t), Api { { a, c }, { f, g } });

    int failures = 0;

    {
        Builder bad;
        auto [bapi, bapi_t] = bad.declare_api();
        auto [x, x_t] = bad.declare_class();
        bad.define_class(std::move(x_t), Class { "X", { x }, {}, meta() });
        bad.define_api(std::move(bapi_t), Api { { x }, {} });
        auto r = bad.finish_cbor(bapi);
        failures += check(!r && r.error().size() == 1 && r.error()[0].kind == gdecl::Problem::Kind::Cycle &&
            gdecl::to_string(r.error()[0]) == "Class#1: cycle through field bases",
            "cycle reported");
    }

    {
        Builder bad;
        auto [bapi, bapi_t] = bad.declare_api();
        auto [x, x_t] = bad.declare_class();
        auto [y, y_t] = bad.declare_class();
        bad.define_class(std::move(x_t), Class { "X", { y }, {}, meta() });
        bad.define_class(std::move(y_t), Class { "Y", { x }, {}, meta() });
        bad.define_api(std::move(bapi_t), Api { { x, y }, {} });
        auto r = bad.finish(bapi);
        failures += check(!r && r.error().size() == 2 &&
            gdecl::to_string(r.error()[0]) ==
                "Class#1: cycle through field bases (together with Class#2)" &&
            gdecl::to_string(r.error()[1]) == "Class#2: cycle through field bases (together with Class#1)",
            "two-node cycle reported");
    }

    {
        check(a < c && !(c < a) && a != c && a == a, "ref ordering");
        std::unordered_set<gdecl::Ref<Class>> set { a, c, a };
        failures += check(set.size() == 2, "ref hash");
        gdecl::Value nan { std::nan("") }, zero { 0.0 }, negzero { -0.0 };
        failures += check(nan == nan && !(zero == negzero), "bitwise value equality");
        gdecl::Canon cn;
        failures += check(gdecl::to_value(cn, 3) == gdecl::Value { int64_t(3) } &&
            gdecl::to_value(cn, uint32_t(7)) == gdecl::Value { int64_t(7) },
            "integral to_value");
        static_assert(std::three_way_comparable<Meta>);
        static_assert(
            std::is_same_v<std::compare_three_way_result_t<Meta>, std::partial_ordering>); // has a double
        static_assert(std::equality_comparable<Class>);
        failures += check(meta() == meta(), "meta equality");
    }

    {
        Builder bad;
        auto [bapi, bapi_t] = bad.declare_api();
        auto [x, x_t] = bad.declare_class();
        bad.define_api(std::move(bapi_t), Api { { x }, {} });
        auto r = bad.finish(bapi);
        failures += check(!r && r.error()[0].kind == gdecl::Problem::Kind::UndefinedNode &&
            gdecl::to_string(r.error()[0]) == "Class#1: declared but never defined",
            "undefined reported");
    }

    {
        Builder bad;
        auto [bapi, bapi_t] = bad.declare_api();
        bad.define_api(std::move(bapi_t), Api { { a }, {} });
        auto r = bad.finish(bapi);
        failures += check(!r && r.error()[0].kind == gdecl::Problem::Kind::ForeignRef, "foreign ref reported");
    }

    if (failures != 0) {
        return 1;
    }

    auto out = b.finish_cbor(api);
    if (!out) {
        fprintf(stderr, "%s\n", gdecl::to_string(out.error()[0]).c_str());
        return 1;
    }

    fwrite(out->data(), 1, out->size(), stdout);
    return 0;
}
