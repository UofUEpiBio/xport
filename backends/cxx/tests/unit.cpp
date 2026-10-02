#include <algorithm>
#include <array>
#include <cstdio>
#include <map>
#include <set>

#include "api/infer.hpp"
#include "api/select.hpp"
#include "callback/contract.hpp"
#include "check.hpp"
#include "config.hpp"
#include "config/options.hpp"
#include "consume/contract.hpp"
#include "contracts/engine.hpp"
#include "direction/contract.hpp"
#include "emission/gad_emit.hpp"
#include "emission/plan.hpp"
#include "emission/shim_emit.hpp"
#include "emission/symbol.hpp"
#include "emission/tar.hpp"
#include "exception/contract.hpp"
#include "gad.hpp"
#include "ownership/contract.hpp"
#include "pointer/contract.hpp"
#include "pointer/resolver.hpp"

using namespace xport;

struct Model {
    Extraction e;
    int unit, f64, i32, str, boolean;

    int add_type(Kind kind, std::string cxx, Dtype dtype = Dtype::I32,
             std::vector<int> args = {}, int decl = -1) {
        Type t;
        t.kind = kind;
        t.dtype = dtype;
        t.cxx = cxx;
        t.display = cxx;
        t.args = std::move(args);
        t.decl = decl;
        e.types.push_back(std::move(t));
        return static_cast<int>(e.types.size()) - 1;
    }

    Model() {
        unit = add_type(Kind::Unit, "void");
        f64 = add_type(Kind::Scalar, "double", Dtype::F64);
        i32 = add_type(Kind::Scalar, "int", Dtype::I32);
        boolean = add_type(Kind::Scalar, "bool", Dtype::Bool);
        str = add_type(Kind::String, "std::string");
    }

    static TypeUse use(int type, Form form = Form::Value) {
        TypeUse u;
        u.type = type;
        u.form = form;
        u.display = "T";
        return u;
    }

    Function &function(std::string name, std::vector<std::string> scope,
               std::vector<TypeUse> params, int ret, std::string file = "/p/inc/toy.h",
               int line = 3) {
        Function f;
        f.name = std::move(name);
        f.scope = std::move(scope);
        for (size_t i = 0; i < params.size(); i++) {
            Parameter p;
            p.name = "p" + std::to_string(i);
            p.use = params[i];
            f.params.push_back(std::move(p));
        }

        f.ret = use(ret);
        f.ret.display = "R";
        f.where = {std::move(file), line, ""};
        e.functions.push_back(std::move(f));
        return e.functions.back();
    }
};

static Options options() {
    Options o;
    o.library = "toy";
    o.input = "/p/inc/toy.h";
    o.include_roots = {"/p/inc"};
    o.exclude_namespaces = {"detail", "internal"};
    return o;
}

static void tar_checks() {
    auto a = write_tar({{"b/y.txt", "2"}, {"a.txt", "hello"}});
    auto b = write_tar({{"a.txt", "hello"}, {"b/y.txt", "2"}});
    check(a && b && *a == *b, "the archive does not depend on entry order");
    check(a && a->size() == 2 * 512 + 512 + 512 + 1024,
          "two small files take a header and a block each, then two empty blocks");
    check(a && a->substr(0, 5) == "a.txt" && a->substr(257, 5) == "ustar",
          "sorted, ustar magic");
    check(a && a->substr(136, 12) == std::string("00000000000\0", 12), "mtime is 0");
    check(!write_tar({{"/abs", ""}}) && !write_tar({{"a/../b", ""}}) &&
          !write_tar({{"a", ""}, {"a", ""}}),
          "bad paths and duplicates are refused");
    std::string deep;
    for (int i = 0; i < 12; i++) {
        deep += "directory/";
    }

    check(write_tar({{deep + "f.txt", "x"}}).has_value(),
          "a long path splits into prefix and name");
    const std::string unsplittable(300, 'x');
    auto pax = write_tar({{unsplittable, "x"}});
    check(pax && pax->size() == 512 + 512 + 512 + 512 + 1024 && (*pax)[156] == 'x' &&
          pax->find(" path=" + unsplittable + "\n") != std::string::npos,
          "an unsplittable path goes in a pax header: header, record block, "
          "header, data block, end");
}

static void symbol_checks() {
    Model m;
    const Function add =
        m.function("add", {"m"}, {Model::use(m.f64), Model::use(m.f64)}, m.f64);
    const Function other = m.function("add", {"m"}, {Model::use(m.f64)}, m.f64);
    const Function by_ref =
        m.function("add", {"m"}, {Model::use(m.f64, Form::ConstLRef)}, m.f64);
    check(canonical_signature(m.e, add) == "m::add(f64,f64)->f64", "canonical signature");
    const std::string s = shim_symbol("toy", m.e, add);
    check(s.starts_with("xp_toy__m_add__") &&
          s.size() == std::string("xp_toy__m_add__").size() + 8,
          "symbol shape");
    check(s != shim_symbol("toy", m.e, other), "the signature is part of the symbol");
    check(shim_symbol("toy", m.e, other) != shim_symbol("toy", m.e, by_ref),
          "how a parameter is passed is too");
    // `a::b_c` and `a_b::c` flatten alike but must not collide
    check(shim_symbol("t", m.e, m.function("b_c", {"a"}, {}, m.unit)) !=
          shim_symbol("t", m.e, m.function("c", {"a_b"}, {}, m.unit)),
          "flattened names still differ by hash");
    std::set<std::string> seen;
    for (int type : {m.f64, m.i32, m.boolean, m.str}) {
        seen.insert(shim_symbol("t", m.e, m.function("f", {}, {Model::use(type)}, m.unit)));
    }

    check(seen.size() == 4, "every parameter type gives a different symbol");
    Function getter = m.function("x", {"C"}, {}, m.i32),
         setter = m.function("x", {"C"}, {}, m.unit),
         method = m.function("x", {"C"}, {}, m.i32);
    getter.kind = FunctionKind::Getter;
    setter.kind = FunctionKind::Setter;
    method.kind = FunctionKind::Method;
    check(std::set<std::string>{shim_symbol("t", m.e, getter), shim_symbol("t", m.e, setter),
                    shim_symbol("t", m.e, method)}
              .size() == 3,
          "getter, setter and method have different symbols");
}

static void overload_order_checks() {
    Model m;
    const int long_type = m.add_type(Kind::Scalar, "long", Dtype::I64);
    const int long_long_type = m.add_type(Kind::Scalar, "long long", Dtype::I64);
    for (int type : {m.i32, long_type, long_long_type}) {
        m.function("over", {}, {Model::use(type)}, m.unit);
    }

    std::array<size_t, 3> order{0, 1, 2};
    const Options opts = options();
    std::map<int, std::string> expected;
    do {
        Extraction model = m.e;
        for (size_t i = 0; i < order.size(); i++) {
            model.functions[i] = m.e.functions[order[i]];
        }

        const auto selection = select(opts, std::move(model));
        auto plan = make_plan(opts, selection);
        check(plan.has_value(), "same-width overloads have distinct shim symbols");
        if (!plan) {
            return;
        }

        std::map<int, std::string> symbols;
        for (size_t i = 0; i < selection.model.functions.size(); i++) {
            symbols.emplace(selection.model.functions[i].params.front().use.type,
                    plan->symbols[i]);
        }

        if (expected.empty()) {
            expected = symbols;
        }

        check(symbols == expected, "reordering overloads cannot change their symbols");
    } while (std::ranges::next_permutation(order).found);
}

static void select_checks() {
    Model m;
    m.function("b", {}, {}, m.unit);
    m.function("a", {}, {}, m.unit);
    m.function("hidden", {"detail"}, {}, m.unit);
    m.function("far", {}, {}, m.unit, "/elsewhere/x.h");
    m.function("over", {}, {Model::use(m.i32)}, m.unit, "/p/inc/sub/o.h");
    m.function("over", {}, {Model::use(m.f64)}, m.unit, "/p/inc/sub/o.h", 9);
    const Selection s = select(options(), std::move(m.e));
    const auto &fs = s.model.functions;
    check(fs.size() == 4 && fs[0].name == "a" && fs[1].name == "b",
          "selected functions are sorted by name");
    check(!s.includes.empty() && s.includes.back() == "toy.h",
          "include spelling is relative to the include root");
    int quiet = 0, loud = 0;
    for (const Skipped &k : s.model.skipped) {
        (k.quiet ? quiet : loud)++;
    }

    check(quiet == 2 && loud == 0, "only the excluded and out-of-root functions are skipped");
    check(std::ranges::find(s.includes, "sub/o.h") == s.includes.begin(),
          "overloaded functions contribute their include");
}

static void class_select_checks() {
    Model m;
    ClassDecl c;
    c.name = "C";
    c.cxx = "::C";
    c.where = {"/p/inc/toy.h", 1, ""};
    m.e.classes.push_back(c);
    const int cls = m.add_type(Kind::Class, "::C", Dtype::I32, {}, 0);
    Function &method = m.function("x", {"C"}, {}, m.i32);
    method.kind = FunctionKind::Method;
    method.owner = 0;
    Function &getter = m.function("x", {"C"}, {}, m.i32);
    getter.kind = FunctionKind::Getter;
    getter.owner = 0;
    for (int i = 0; i < 2; i++) {
        Function &ctor = m.function(
            "new", {"C"},
            i == 0 ? std::vector<TypeUse>{} : std::vector<TypeUse>{Model::use(m.i32)}, cls);
        ctor.kind = FunctionKind::Ctor;
        ctor.owner = 0;
    }

    const Selection s = select(options(), std::move(m.e));
    check(s.model.functions.size() == 3 && s.model.functions[0].kind == FunctionKind::Method,
          "the field named like a method is dropped and both constructors remain");
    int loud = 0;
    for (const Skipped &k : s.model.skipped) {
        loud += k.quiet ? 0 : 1;
    }

    check(loud == 1, "the field is reported");
}

struct Row {
    const char *name;
    Kind type;
    Form form;
    bool result;
    Own own;
    bool writable;
    bool nullable;
    Dir dir;
};

static void inference_table() {
    const Row rows[] = {
        {"class by value, parameter", Kind::Class, Form::Value, false, Own::Owned, true, false,
         Dir::In},
        {"const T&, parameter", Kind::Class, Form::ConstLRef, false, Own::Borrowed, false,
         false, Dir::In},
        {"T&, parameter", Kind::Class, Form::LRef, false, Own::Borrowed, true, false, Dir::In},
        {"const T*, parameter", Kind::Class, Form::ConstPointer, false, Own::Borrowed, false,
         true, Dir::In},
        {"T*, parameter", Kind::Class, Form::Pointer, false, Own::Borrowed, true, true,
         Dir::In},
        {"unique_ptr, parameter", Kind::Class, Form::UniquePtr, false, Own::Owned, true, true,
         Dir::In},
        {"shared_ptr, parameter", Kind::Class, Form::SharedPtr, false, Own::Shared, true, true,
         Dir::In},
        {"weak_ptr, parameter", Kind::Class, Form::WeakPtr, false, Own::Weak, true, false,
         Dir::In},
        {"class by value, result", Kind::Class, Form::Value, true, Own::Owned, true, false,
         Dir::In},
        {"unique_ptr, result", Kind::Class, Form::UniquePtr, true, Own::Owned, true, true,
         Dir::In},
        {"shared_ptr, result", Kind::Class, Form::SharedPtr, true, Own::Shared, true, true,
         Dir::In},
        {"const T&, result", Kind::Class, Form::ConstLRef, true, Own::Borrowed, false, false,
         Dir::In},
        {"T*, result", Kind::Class, Form::Pointer, true, Own::Borrowed, true, true, Dir::In},
        {"string by value, parameter", Kind::String, Form::Value, false, Own::Owned, false,
         false, Dir::In},
        {"const string&, parameter", Kind::String, Form::ConstLRef, false, Own::Borrowed, false,
         false, Dir::In},
        {"string&, parameter", Kind::String, Form::LRef, false, Own::Borrowed, true, false,
         Dir::InOut},
        {"int&, parameter", Kind::Scalar, Form::LRef, false, Own::Borrowed, true, false,
         Dir::InOut},
        {"string, result", Kind::String, Form::Value, true, Own::Owned, false, false, Dir::In},
    };
    for (const Row &row : rows) {
        Model m;
        ClassDecl c;
        c.name = "C";
        m.e.classes.push_back(c);
        const int type = row.type == Kind::Class
                     ? m.add_type(Kind::Class, "::C", Dtype::I32, {}, 0)
                 : row.type == Kind::String ? m.str
                                : m.i32;
        Function &f = row.result
                  ? m.function("f", {}, {}, type)
                  : m.function("f", {}, {Model::use(type, row.form)}, m.unit);
        if (row.result) {
            f.ret.form = row.form;
        }

        infer(m.e);
        const TypeUse &use =
            row.result ? m.e.functions[0].ret : m.e.functions[0].params[0].use;
        const Dir dir = row.result ? Dir::In : m.e.functions[0].params[0].dir;
        const bool ok = use.access.own == row.own && use.access.writable == row.writable &&
                use.access.nullable == row.nullable && dir == row.dir &&
                !use.why.empty();
        if (!ok) {
            std::fprintf(stderr, "inference row: %s\n", row.name);
        }

        check(ok, "inference table row");
    }

    {
        Model m;
        Function &f = m.function("f", {}, {Model::use(m.str, Form::LRef)}, m.unit);
        f.params[0].written_first = true;
        infer(m.e);
        check(m.e.functions[0].params[0].dir == Dir::Out, "assigned before read: Out");
    }

    {
        Model m;
        ClassDecl c;
        c.name = "C";
        m.e.classes.push_back(c);
        const int cls = m.add_type(Kind::Class, "::C", Dtype::I32, {}, 0);
        Function &method = m.function("g", {"C"}, {}, cls);
        method.kind = FunctionKind::Method;
        method.owner = 0;
        method.ret.form = Form::LRef;
        m.function("h", {}, {}, cls).ret.form = Form::LRef;
        Function &pointer = m.function("p", {"C"}, {}, cls);
        pointer.kind = FunctionKind::Method;
        pointer.owner = 0;
        pointer.ret.form = Form::Pointer;
        infer(m.e);
        check(m.e.functions[0].ret.access.parent == ParentKind::Self,
              "a method's reference result is Borrowed Self");
        check(m.e.functions[1].ret.access.parent == ParentKind::Unknown &&
              m.e.warnings.size() == 1,
              "a free function's is Borrowed Unknown, with a warning");
        check(m.e.functions[2].ret.access.parent == ParentKind::Self &&
              m.e.warnings.size() == 1,
              "the borrowed raw member-pointer convention produces no extra warning");
    }
}
