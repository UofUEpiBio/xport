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

static Plan plan_of(const Options &o, const Selection &s) {
    auto plan = make_plan(o, s);
    if (!plan) {
        std::fprintf(stderr, "plan: %s\n", plan.error().c_str());
        std::exit(1);
    }

    return std::move(*plan);
}

static void gad_checks() {
    Model m;
    m.function("add", {}, {Model::use(m.f64), Model::use(m.f64)}, m.f64);
    m.function("count", {}, {}, m.i32);
    m.function("reset", {}, {}, m.unit);
    const Options o = options();
    Selection s = select(o, std::move(m.e));
    infer(s.model);
    const Plan plan = plan_of(o, s);
    auto cbor = build_gad_cbor(plan);
    check(cbor.has_value(), "GAD builds");
    if (!cbor) {
        return;
    }

    auto graph = gad::Graph::of_cbor(*cbor);
    check(graph.has_value(), "the generated reader accepts the frontend's GAD");
    if (!graph) {
        return;
    }

    const gad::Api &api = (*graph)[graph->root()];
    check(api.library == "toy" && api.shim_header == "xp_toy.h" && api.functions.size() == 3,
          "api header");
    check(api.types.size() == 3, "f64, i32 and void are one node each, shared by every use");
    const gad::Function &add = (*graph)[api.functions[0]];
    check(add.name == "add" && add.shim_symbol == plan.symbols[0] && add.params.size() == 2 &&
          add.params[0].ty.ty == add.params[1].ty.ty && add.params[0].ty.ty == add.ret.ty,
          "add: symbol is data, its three f64 uses share a node");
    check(add.origin.decided_by == gad::Decider::Inferred && add.origin.loc == "toy.h:3",
          "origin");
    check(add.params[0].dir == gad::Direction::In && !add.params[0].ty.why.because.empty(),
          "every use carries its access and the reason");
    check(std::holds_alternative<gad::TypeKind::Unit>(
          (*graph)[(*graph)[api.functions[2]].ret.ty].kind.v),
          "void result");
}

static void sharing_checks() {
    Model m;
    const int view = m.add_type(Kind::String, "std::string_view");
    m.e.types[static_cast<size_t>(view)].view = true;
    const int opt_str =
        m.add_type(Kind::Optional, "std::optional<std::string>", Dtype::I32, {m.str});
    const int opt_view =
        m.add_type(Kind::Optional, "std::optional<std::string_view>", Dtype::I32, {view});
    m.function("f", {},
           {Model::use(m.str), Model::use(view), Model::use(opt_str), Model::use(opt_view)},
           m.unit);
    const Options o = options();
    Selection s = select(o, std::move(m.e));
    infer(s.model);
    const Plan plan = plan_of(o, s);
    check(plan.gad_of[static_cast<size_t>(m.str)] == plan.gad_of[static_cast<size_t>(view)],
          "string and string_view share a type");
    check(plan.gad_of[static_cast<size_t>(opt_str)] ==
          plan.gad_of[static_cast<size_t>(opt_view)],
          "so do the optionals of them");
    const std::string header = layer2_header(plan);
    check(header.find("xp_toy__opt0") != std::string::npos &&
          header.find("xp_toy__opt1") == std::string::npos,
          "the shared optional is declared once");
}

static void config_checks() {
    config::Builder b;
    auto [root, ticket] = b.declare_settings();
    b.define_settings(std::move(ticket),
              config::Settings{"toy",
                       config::Input{config::Input::Header{"/p/toy.h"}},
                       {"-Ix"},
                       {"/p"},
                       {"detail"},
                       config::ExceptionNames::PreferRtti});
    auto cbor = b.finish_cbor(root);
    check(cbor.has_value(), "config builds");
    if (!cbor) {
        return;
    }

    auto o = options_from_config(*cbor);
    check(o && o->library == "toy" && o->header_mode && o->input == "/p/toy.h" &&
          o->flags == std::vector<std::string>{"-Ix"} &&
          o->include_roots == std::vector<std::string>{"/p"} &&
          o->exclude_namespaces == std::vector<std::string>{"detail"} &&
          o->exception_names == ExceptionNames::PreferRtti,
          "Config reads back into Options");
    config::Builder c;
    auto [croot, cticket] = c.declare_settings();
    c.define_settings(
        std::move(cticket),
        config::Settings{"toy",
                 config::Input{config::Input::CompileCommands{"/b/cc.json"}},
                 {},
                 {"/p"},
                 {},
                 config::ExceptionNames::Hardcoded});
    auto commands = options_from_config(c.finish_cbor(croot).value_or(""));
    check(commands && !commands->header_mode && commands->input == "/b/cc.json" &&
          commands->exception_names == ExceptionNames::Hardcoded,
          "compile_commands input");
    const auto bad = options_from_config("not cbor");
    check(!bad && bad.error().find("invalid") != std::string::npos,
          "a bad document is an error");
}

static void shim_checks() {
    Model m;
    m.function("add", {"m"}, {Model::use(m.f64), Model::use(m.f64)}, m.f64);
    m.function("count", {}, {}, m.i32);
    m.function("flag", {}, {Model::use(m.boolean)}, m.boolean);
    m.function("greet", {}, {Model::use(m.str, Form::ConstLRef)}, m.str);
    m.function("bump", {}, {Model::use(m.i32, Form::LRef)}, m.unit);
    const Options o = options();
    Selection s = select(o, std::move(m.e));
    infer(s.model);
    const Plan plan = plan_of(o, s);
    const auto &fs = s.model.functions; // sorted by name: bump, count, flag, greet, m::add
    check(fs[0].name == "bump" && fs[4].name == "add", "sorted");
    const std::string h = layer2_header(plan);
    check(h.find("xp_status " + plan.symbols[4] +
             "(double a0, double a1, double *out, xp_error **err);") != std::string::npos,
          "layer 2 prototype for add (scalars by value, result through out, "
          "trailing err)");
    check(h.find("xp_status " + plan.symbols[1] + "(int32_t *out, xp_error **err);") !=
          std::string::npos,
          "layer 2: count takes no arguments");
    check(h.find("xp_status " + plan.symbols[2] +
             "(uint8_t a0, uint8_t *out, xp_error **err);") != std::string::npos,
          "bool is uint8_t");
    check(h.find("xp_status " + plan.symbols[3] +
             "(xp_str a0, xp_str *out, xp_release *release, xp_error **err);") !=
          std::string::npos,
          "a string result comes with the release that frees what it views");
    check(h.find("xp_status " + plan.symbols[0] +
             "(int32_t a0, int32_t *out0, xp_error **err);") != std::string::npos,
          "an in/out scalar goes in by value and comes back through out0, with "
          "no release");
    const std::string cpp = layer1_source(plan);
    check(cpp.find("*out = static_cast<double>(::m::add(std::move(p0), "
               "std::move(p1)));") != std::string::npos &&
          cpp.find("auto p0 = static_cast<double>(a0);") != std::string::npos,
          "layer 1 converts each argument and calls the qualified provider "
          "function");
    check(cpp.find("return xport::guard<xport::NameSource::PreferHardcoded>(err, "
               "{}, [&] {") != std::string::npos &&
          cpp.find("#include \"xport_cxx.hpp\"") != std::string::npos,
          "layer 1 runs every call inside xport::guard, which turns exceptions "
          "into errors");
    check(cpp.find("#include \"toy.h\"") != std::string::npos &&
          cpp.find("*out = static_cast<uint8_t>((::flag(std::move(p0))) ? 1 "
               ": 0);") != std::string::npos,
          "provider include, bool conversions");
    check(cpp.find("*out = strings.copy(::greet(std::as_const(p0)));") != std::string::npos &&
          cpp.find("*release = xport::release_of(std::move(box));") != std::string::npos,
          "a string result is built in a box the consumer releases");
    const auto files = shim_files(plan);
    check(files.size() == 2 && files[0].path == "xp_toy.h" && files[1].path == "xp_toy.cpp",
          "the frontend emits layer 2 and layer 1 only: the runtime headers are "
          "the driver's");
}

static void exception_checks() {
    Model m;
    Function &f = m.function("risky", {}, {}, m.unit);
    f.throws = {{"lib::Specific", "::lib::Specific"}, {"lib::Base", "::lib::Base"}};
    Options o = options();
    o.exception_names = ExceptionNames::Hardcoded;
    Selection s = select(o, std::move(m.e));
    infer(s.model);
    const Plan plan = plan_of(o, s);
    const std::string cpp = layer1_source(plan);
    check(cpp.find("xport::guard<xport::NameSource::Hardcoded, ::lib::Specific, "
               "::lib::Base>(err, { \"lib::Specific\", \"lib::Base\" }") !=
          std::string::npos,
          "the listed exception types are catch clauses, derived before base, "
          "with their literal names");
    check(cpp.find("#error") == std::string::npos, "no RTTI requirement unless asked for");
    o.exception_names = ExceptionNames::Rtti;
    check(layer1_source(plan_of(o, s)).find("#error") != std::string::npos,
          "rtti mode refuses a shim compiled without RTTI");
    auto cbor = build_gad_cbor(plan);
    auto graph = gad::Graph::of_cbor(cbor.value_or(""));
    check(graph.has_value(), "the GAD reads back");
    if (graph) {
        const gad::Api &api = (*graph)[graph->root()];
        check((*graph)[api.functions[0]].throws ==
              std::vector<std::string>{"lib::Specific", "lib::Base"},
              "the GAD records the names");
    }
}

static std::string refusal(const PointerSite &site, const char *configured,
               const char *inline_facts = "") {
    auto facts = parse_pointer_facts(configured);
    auto stated = parse_pointer_facts(inline_facts);
    if (!facts || !stated) {
        return "bad facts";
    }

    // Supply the defaults explicitly to test validation in isolation.
    if (!facts->nullable && !site.reference && facts->extent == ExtentKind::One) {
        facts->nullable = true;
    }

    if (!facts->writable && !site.pointee_const) {
        facts->writable = true;
    }

    auto resolved = assemble_pointer(site, *facts, *stated);
    return resolved ? "" : resolved.error();
}

static bool mentions(const std::string &text, const char *needle) {
    return text.find(needle) != std::string::npos;
}

static void pointer_checks() {
    check(parse_pointer_facts("extent:param:n, lifetime:object").has_value(),
          "facts parse with spaces");
    check(!parse_pointer_facts("extent:0").has_value() &&
          !parse_pointer_facts("lifetime:later").has_value() &&
          !parse_pointer_facts("speed:fast").has_value() &&
          !parse_pointer_facts("extent").has_value(),
          "bad facts are refused, not ignored");
    auto entries =
        parse_pointer_entries({"lib::f#xs#elem=extent:one", "lib::g#r=lifetime:call"});
    check(entries && entries->size() == 2 && (*entries)[0].path == "elem" &&
          (*entries)[1].path.empty(),
          "configured entries split into declaration, parameter and path");
    check(!parse_pointer_entries({"lib::f=extent:one"}).has_value(),
          "an entry needs a parameter");

    PointerSite site;
    site.declaration = "lib::f";
    site.where = "parameter 'xs'";
    site.parameters = {"xs", "n"};
    site.self_index = 0;
    site.top_level_parameter = true;
    site.pointee_const = true;
    check(mentions(refusal(site, ""), "missing pointer fact 'extent'"),
          "a pointer with no extent is refused");
    check(mentions(refusal(site, "extent:one"), "missing pointer fact 'lifetime'"),
          "an input pointer with no lifetime is refused");
    check(refusal(site, "extent:one,lifetime:call").empty(),
          "extent and lifetime are enough for a read-only pointer");
    check(refusal(site, "extent:one", "lifetime:call").empty(), "facts combine across sources");
    auto resolved = assemble_pointer(
        site, *parse_pointer_facts("extent:one,nullable:true,lifetime:program"),
        *parse_pointer_facts("lifetime:call"));
    check(resolved && resolved->lifetime == Lifetime::Call &&
          resolved->decided_by == RepresentationSource::Inline,
          "an inline fact wins over a configured one");
    resolved = assemble_pointer(
        site, *parse_pointer_facts("extent:one,nullable:true,lifetime:call"), {});
    check(resolved && resolved->decided_by == RepresentationSource::Config,
          "a configured fact is attributed to the config");

    PointerSite reference = site;
    reference.reference = true;
    check(mentions(refusal(reference, ""), "missing pointer fact 'lifetime'"),
          "assembly requires a resolved reference lifetime");
    resolved = assemble_pointer(reference, *parse_pointer_facts("lifetime:call"), {});
    check(resolved && resolved->extent == ExtentKind::One && !resolved->nullable &&
          resolved->lifetime == Lifetime::Call,
          "the type establishes one non-null value and the contract supplies the lifetime");
    check(mentions(refusal(reference, "nullable:true"), "cannot be nullable"),
          "a reference cannot be made nullable");

    PointerSite writable = site;
    writable.pointee_const = false;
    check(refusal(writable, "extent:one,lifetime:call").empty(),
          "a lone writable pointer is unique by construction");
    check(refusal(writable, "extent:one,lifetime:call", "writable:true").empty() &&
          refusal(writable, "extent:one,lifetime:call,writable:false").empty(),
          "a source can narrow mutability");
    check(mentions(refusal(site, "extent:one,lifetime:call,writable:true"),
               "contradicts the const pointee"),
          "a source cannot widen it");
    writable.has_object = true;
    check(mentions(refusal(writable, "extent:one,lifetime:object"), "cannot outlive the call"),
          "retained writable storage is refused");
    site.has_object = false;
    check(mentions(refusal(site, "extent:one,lifetime:object"), "lifetime:object needs"),
          "object storage needs an object to hold it");
    site.has_object = true;
    check(refusal(site, "extent:one,lifetime:object").empty(), "and has it with a receiver");

    PointerSite nested = writable;
    nested.nested = true;
    nested.top_level_parameter = false;
    check(mentions(refusal(nested, "extent:one,lifetime:call"), "missing pointer fact 'alias'"),
          "writable pointers in one value must say whether they alias");
    check(refusal(nested, "extent:one,lifetime:call,alias:unique").empty(),
          "alias:unique is accepted");
    check(
        mentions(refusal(nested, "extent:one,lifetime:call,alias:identity"), "alias:identity"),
        "alias:identity is refused until the shim can honor it");
    nested.pointee_const = true;
    check(refusal(nested, "extent:one,lifetime:call").empty(),
          "read-only pointers cannot alias observably");

    PointerSite buffer = site;
    check(mentions(refusal(buffer, "extent:param:missing,lifetime:call"),
               "must name another parameter"),
          "an extent parameter must exist");
    resolved =
        assemble_pointer(buffer, *parse_pointer_facts("extent:param:n,lifetime:call"), {});
    check(resolved && resolved->param == 1 && !resolved->nullable,
          "an extent parameter resolves to its index; a buffer is not null");
    check(
        mentions(refusal(buffer, "extent:3,lifetime:call,nullable:true"), "cannot be nullable"),
        "a buffer is not nullable");
    buffer.top_level_parameter = false;
    check(mentions(refusal(buffer, "extent:param:n,lifetime:call"), "whole parameter"),
          "a parameter extent only applies to a whole parameter");

    PointerSite output = site;
    output.input = false;
    check(refusal(output, "extent:one").empty(),
          "a read pointer needs no lifetime: it is copied");
    check(mentions(refusal(output, "extent:one,lifetime:object"),
               "lifetime:object is not possible"),
          "and has no other");
    output.pointee_const = false;
    check(mentions(refusal(output, "extent:one"), "write-through"),
          "a writable pointer into provider storage is refused");
    check(refusal(output, "extent:one,writable:false").empty(),
          "unless it is declared a snapshot");
}

static contracts::Schema toy_schema() {
    contracts::Schema schema;
    schema.noun = "toy";
    schema.fields = {{"site.big", contracts::ValueType::Bool, {}},
             {"site.kind",
              contracts::ValueType::Choice,
              {{"a", contracts::Value{std::string("a")}},
               {"b", contracts::Value{std::string("b")}}}}};
    contracts::FactDef size;
    size.name = "size";
    size.tags = {"small", "large"};
    contracts::FactDef flag;
    flag.name = "flag";
    flag.type = contracts::ValueType::Bool;
    flag.depends_on = {"size"};
    flag.required = [](const contracts::Site &, const contracts::FactSet &) { return true; };
    flag.missing = [](const contracts::Site &) {
        return std::string("missing toy fact 'flag'");
    };
    // declared before size so the dependency, not the order, must put size first
    schema.facts = {flag, size};
    schema.constraints.push_back({"large-is-unflagged",
                      [](const contracts::Site &, const contracts::FactSet &facts,
                     const contracts::Origins &) -> std::optional<std::string> {
                          const auto size = facts.find("size");
                          const auto flag = facts.find("flag");
                          if (size != facts.end() && flag != facts.end() &&
                          std::get<std::string>(size->second) == "large" &&
                          std::get<bool>(flag->second)) {
                              return "a large value cannot be flagged";
                          }
                          return std::nullopt;
                      }});
    return schema;
}

static contracts::Site toy_site(bool big) {
    contracts::Site site;
    site.where = "toy site";
    site.fields["site.big"] = contracts::Value{big};
    site.fields["site.kind"] = contracts::Value{std::string("a")};
    return site;
}

static void engine_checks() {
    using contracts::Value;
    auto engine = contracts::Engine::make(toy_schema());
    check(engine && engine->order() == std::vector<std::string>{"size", "flag"},
          "a fact resolves after the facts it depends on");
    check(engine && engine
                ->add_rules(contracts::Tier::Profile,
                    {"p/flag: resolved.size == 'small' => flag:true",
                     "p/large: site.big => size:large",
                     "p/small: not site.big => size:small"})
                .has_value(),
          "rules that read a resolved fact load");
    auto small = engine->resolve(toy_site(false), {});
    check(small && small->facts.at("flag") == Value{true} &&
          small->origins.at("flag").source == "p/flag" &&
          small->origins.at("flag").kind == contracts::Origin::Kind::ProfileRule,
          "a rule reads the fact resolved before it, and the origin names the rule");
    auto large = engine->resolve(toy_site(true), {});
    check(!large && large.error().find("missing toy fact 'flag'") != std::string::npos,
          "an unknown fact is not false: no rule answered, so a required fact is missing");
    auto stated = engine->resolve(toy_site(true), {{"annotation", {{"flag", Value{false}}}}});
    check(stated && stated->facts.at("flag") == Value{false} &&
          stated->origins.at("flag").kind == contracts::Origin::Kind::Explicit,
          "an explicit false is a value");
    auto conflict = engine->resolve(toy_site(true), {{"annotation", {{"flag", Value{true}}}}});
    check(!conflict && conflict.error().find("toy site: a large value") == 0,
          "a client constraint is reported at the site");
    auto overridden = engine->resolve(
        toy_site(false),
        {{"annotation", {{"size", Value{std::string("large")}}}},
         {"config", {{"size", Value{std::string("small")}}, {"flag", Value{false}}}}});
    check(overridden && overridden->facts.at("size") == Value{std::string("large")} &&
          overridden->origins.at("size").source == "annotation" &&
          overridden->origins.at("flag").source == "config",
          "layers win fact by fact, strongest first");
    contracts::Site with_evidence = toy_site(true);
    with_evidence.evidence["size"] = {Value{std::string("small")}, "evidence: a test"};
    auto observed = engine->resolve(with_evidence, {});
    check(observed && observed->origins.at("size").kind == contracts::Origin::Kind::Evidence &&
          observed->reasons.size() == 2,
          "evidence answers before any rule");
    check(engine->unused_rules().empty(), "profile rules are never reported as unused");

    auto tiers = contracts::Engine::make(toy_schema());
    check(tiers && tiers
               ->add_rules(contracts::Tier::Project,
                       {"mine/any: site.big => size:small, flag:false",
                    "mine/kind: site.big and site.kind == 'a' => size:large",
                    "mine/idle: not site.big => flag:true"})
               .has_value(),
          "project rules load");
    auto picked = tiers->resolve(toy_site(true), {});
    check(picked && picked->facts.at("size") == Value{std::string("large")} &&
          picked->facts.at("flag") == Value{false} && picked->project_rule,
          "rules contribute different facts to one site and the more specific wins");
    check(tiers->unused_rules() ==
          std::vector<std::string>{"toy rule 'mine/idle' answered no question"},
          "a project rule that answered nothing is reported");
    auto tie = contracts::Engine::make(toy_schema());
    check(tie &&
          tie->add_rules(contracts::Tier::Project,
                 {"a: site.big => size:small", "b: site.big => size:large"})
              .has_value() &&
          tie->resolve(toy_site(true), {})
              .error()
              .find("equally specific and disagree about size") != std::string::npos,
          "equally specific rules that disagree are an error");

    auto strict_schema = contracts::Engine::make(toy_schema());
    check(strict_schema
              ->add_rules(contracts::Tier::Project, {"r: site.kind == 'c' => size:large"})
              .error()
              .find("'c' is not a value of site.kind") != std::string::npos,
          "an unknown value is refused when the rule loads");
    check(
        !strict_schema->add_rules(contracts::Tier::Project, {"r: site.big => size:huge"})
            .has_value() &&
        !strict_schema->add_rules(contracts::Tier::Project, {"r: site.nope => size:large"})
             .has_value() &&
        !strict_schema->add_rules(contracts::Tier::Project, {"r: site.big => weight:3"})
             .has_value() &&
        !strict_schema->add_rules(contracts::Tier::Project, {"r: site.big =>"}).has_value(),
        "an invalid value, field, fact or empty assignment is refused");
    auto own = strict_schema->add_rules(contracts::Tier::Project,
                        {"loop: resolved.size == 'small' => size:large"});
    check(!own, "a rule cannot set a fact from its own resolution");
    auto cyclic =
        strict_schema->add_rules(contracts::Tier::Project, {"a: resolved.flag => size:large"});
    check(!cyclic && cyclic.error().find("cyclic") != std::string::npos &&
          cyclic.error().find("flag -> size -> flag") != std::string::npos,
          "rules that make facts depend on each other in a cycle are diagnosed");
    check(strict_schema->add_rules(contracts::Tier::Project, {"ok: site.big => size:large"})
          .has_value(),
          "a refused rule set leaves the engine usable");
    contracts::Schema bad = toy_schema();
    bad.facts[1].depends_on = {"flag"};
    check(!contracts::Engine::make(bad).has_value(), "a cycle in the definitions is diagnosed");
    bad = toy_schema();
    bad.facts[1].depends_on = {"nothing"};
    check(!contracts::Engine::make(bad).has_value(),
          "so is a dependency on a fact nobody defines");
}
