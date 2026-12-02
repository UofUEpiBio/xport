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

static void callback_checks() {
    check(parse_callback_facts("invocation:any_thread").has_value() &&
          !parse_callback_facts("invocation:sometimes").has_value() &&
          !parse_callback_facts("speed:fast").has_value(),
          "an invocation context is one of the two the schema names");
    check(!CallbackContractResolver::make({"lib::f=invocation:any_thread"}).has_value(),
          "a contract needs a parameter");
    auto resolver = CallbackContractResolver::make({"lib::f#cb=invocation:any_thread",
                            "lib::g#cb=invocation:calling_thread",
                            "lib::nowhere#cb=invocation:any_thread"});
    check(resolver.has_value(), "callback contracts load");
    CallbackSite site;
    site.declaration = "lib::f";
    site.instance = "t.h:1";
    site.parameter = "cb";
    site.where = "parameter 'cb'";
    auto configured = resolver->resolve(site, {});
    check(configured && *configured && (*configured)->context == Invocation::AnyThread &&
          (*configured)->decided_by == RepresentationSource::Config,
          "a configured contract states the context");
    auto stated = resolver->resolve(site, *parse_callback_facts("invocation:calling_thread"));
    check(stated && *stated && (*stated)->context == Invocation::CallingThread &&
          (*stated)->decided_by == RepresentationSource::Inline,
          "an inline annotation wins over the configuration");
    site.declaration = "lib::h";
    auto unspecified = resolver->resolve(site, {});
    check(unspecified && !*unspecified,
          "an unspecified context is unknown, not calling-thread");
    site.declaration = "lib::g";
    site.parameter = "other";
    auto elsewhere = resolver->resolve(site, {});
    check(elsewhere && !*elsewhere, "a contract names its parameter");
    check(resolver->unused().size() == 2 && mentions(resolver->unused()[0], "'lib::g'") &&
          mentions(resolver->unused()[1], "'lib::nowhere'"),
          "contracts that matched no callable are reported");
}

static void ownership_checks() {
    OwnershipSite site;
    site.declaration = "lib::f";
    site.instance = "t.h:1";
    site.handle = true;
    site.form = Form::LRef;
    site.native = Own::Borrowed;
    site.candidates = {{"a", true, 0}, {"n", false, 1}};
    auto resolver = OwnershipResolver::make({{"lib::f#return=parent:param:a"}, {}});
    check(resolver.has_value(), "ownership facts load");
    auto plain = OwnershipResolver::make({});
    auto free = plain->resolve(site, {});
    check(free && free->own == Own::Borrowed && free->parent == ParentKind::Unknown &&
          !free->parent_stated,
          "a free function's borrowed result has no known parent");
    site.function = FunctionKind::Method;
    site.has_receiver = true;
    auto member = plain->resolve(site, {});
    check(member && member->parent == ParentKind::Self && member->parent_stated,
          "a member's borrowed result borrows its receiver");
    auto bare = OwnershipResolver::make({{}, {}, RuleProfile::None});
    auto unknown = bare->resolve(site, {});
    check(unknown && unknown->parent == ParentKind::Unknown && !unknown->parent_stated,
          "with no profile a member's result borrows from nothing in particular");
    site.form = Form::Value;
    site.native = Own::Owned;
    auto owned = plain->resolve(site, {});
    check(owned && owned->own == Own::Owned,
          "a result by value is owned and has no parent to find");
    site.form = Form::LRef;
    site.native = Own::Borrowed;
    site.function = FunctionKind::Free;
    site.has_receiver = false;
    auto named = resolver->resolve(site, {});
    check(named && named->parent == ParentKind::Param && named->parent_param == 0,
          "a configured fact names a borrowed handle parameter");
    auto stronger = resolver->resolve(site, *parse_ownership_facts("parent:static"));
    check(stronger && stronger->parent == ParentKind::Static,
          "a directive wins over a configured fact");
    check(!plain->resolve(site, *parse_ownership_facts("parent:param:n")).has_value(),
          "a parent must be a borrowed handle parameter");
    check(!plain->resolve(site, *parse_ownership_facts("parent:self")).has_value(),
          "self needs a receiver");
    check(!plain->resolve(site, *parse_ownership_facts("ownership:owned")).has_value(),
          "a reference cannot be taken over");
    site.form = Form::Pointer;
    auto taken = plain->resolve(site, *parse_ownership_facts("ownership:owned"));
    check(taken && taken->own == Own::Owned, "a raw pointer to a class can be taken over");
    site.handle = false;
    check(!plain->resolve(site, *parse_ownership_facts("parent:static")).has_value(),
          "a stated parent applies to a handle result");
    auto ruled = OwnershipResolver::make({{},
                          {"mine/static: resolved.ownership == 'borrowed' and "
                           "not result.handle => parent:static"}});
    check(ruled && ruled->resolve(site, {}) &&
          ruled->resolve(site, {})->parent == ParentKind::Static,
          "a project rule can set the parent from the resolved ownership");
    check(!OwnershipResolver::make({{}, {"loop: resolved.parent == 'self' => parent:static"}})
           .has_value(),
          "a rule cannot set a fact from its own resolution");
}

static void parameter_contract_checks() {
    DirectionSite site;
    site.declaration = "lib::f";
    site.instance = "t.h:1";
    site.parameter = "x";
    site.where = "parameter 'x'";
    site.kind = DirectionKind::Value;
    site.form = Form::LRef;
    site.writable = true;
    site.output_slot = true;
    auto plain = DirectionResolver::make({}, {});
    auto inout = plain->resolve(site, {});
    check(inout && inout->direction == Dir::InOut && inout->stated_by.empty(),
          "a writable slot the body may read goes in and comes back");
    site.written_first = true;
    auto output = plain->resolve(site, {});
    check(output && output->direction == Dir::Out,
          "a slot the body assigns first is an output");
    site.buffer = true;
    auto buffer = plain->resolve(site, {});
    check(buffer && buffer->direction == Dir::InOut, "a buffer is never only an output");
    site.buffer = false;
    auto stated = plain->resolve(site, *parse_direction_facts("direction:in"));
    check(stated && stated->direction == Dir::In, "a stated direction wins over the evidence");
    site.output_slot = false;
    check(mentions(plain->resolve(site, *parse_direction_facts("direction:out")).error_or(""),
               "also read by the callee"),
          "an output needs a slot the call can fill");
    site.writable = false;
    site.written_first = false;
    auto read = plain->resolve(site, {});
    check(read && read->direction == Dir::In, "a read-only parameter is an input");
    check(mentions(plain->resolve(site, *parse_direction_facts("direction:inout")).error_or(""),
               "read-only"),
          "a read-only parameter cannot come back");
    site.kind = DirectionKind::Span;
    site.writable = true;
    check(mentions(plain->resolve(site, *parse_direction_facts("direction:in")).error_or(""),
               "updated values"),
          "a span's changes come back");
    auto ruled = DirectionResolver::make({}, {"mine/ns: param.writable => direction:in"});
    site.kind = DirectionKind::Value;
    auto by_rule = ruled->resolve(site, {});
    check(by_rule && by_rule->direction == Dir::In && by_rule->stated_by == "rule mine/ns",
          "a project rule beats the conventions and is named");

    auto bare = DirectionResolver::make({}, {}, RuleProfile::None);
    site.kind = DirectionKind::Value;
    site.writable = true;
    site.output_slot = true;
    check(mentions(bare->resolve(site, {}).error_or(""), "missing direction fact"),
          "with no profile a writable slot needs a stated direction");
    auto given = bare->resolve(site, *parse_direction_facts("direction:out"));
    check(given && given->direction == Dir::Out, "and a stated one is enough");
    auto bare_consume = ConsumeResolver::make({}, {}, RuleProfile::None);
    ConsumeSite pointer_arg;
    pointer_arg.declaration = "lib::g";
    pointer_arg.parameter = "t";
    pointer_arg.where = "parameter 't'";
    pointer_arg.form = Form::Pointer;
    check(mentions(bare_consume->resolve(pointer_arg, {}).error_or(""),
               "missing consume fact 'nullable'"),
          "with no profile a class pointer needs a stated nullability");
    pointer_arg.form = Form::LRef;
    check(bare_consume->resolve(pointer_arg, {}).has_value(),
          "but a reference needs nothing: the type settles it");

    ConsumeSite arg;
    arg.declaration = "lib::g";
    arg.parameter = "t";
    arg.where = "parameter 't'";
    arg.form = Form::Pointer;
    auto consume = ConsumeResolver::make({}, {});
    auto pointer = consume->resolve(arg, {});
    check(pointer && pointer->own == Own::Borrowed && pointer->nullable && pointer->writable,
          "a class pointer is borrowed and may be null");
    auto never = consume->resolve(arg, {std::nullopt, false, std::nullopt});
    check(never && !never->nullable, "a directive can say it is never null");
    arg.form = Form::LRef;
    check(mentions(consume->resolve(arg, {std::nullopt, true, std::nullopt}).error_or(""),
               "never null"),
          "a reference cannot be made nullable");
    arg.form = Form::Value;
    arg.copyable = true;
    auto copied = consume->resolve(arg, {});
    check(copied && copied->own == Own::Owned, "a class by value is owned by the callee");
    check(consume->resolve(arg, {Own::Owned, std::nullopt, std::nullopt}).has_value() &&
          !consume->resolve(arg, {Own::Shared, std::nullopt, std::nullopt}).has_value(),
          "ownership can restate the type but not change it");
    arg.form = Form::ConstPointer;
    check(mentions(consume->resolve(arg, {std::nullopt, std::nullopt, true}).error_or(""),
               "const-ness settles mutability"),
          "const-ness settles mutability");

    ExceptionSite fn;
    fn.declaration = "lib::h";
    auto exceptions = ExceptionResolver::make({"lib::h#function=reporting:status"}, {});
    auto status = exceptions->status_only(fn, {});
    check(status && status->status_only && status->stated_by == "config fact",
          "a configured fact selects status reporting");
    fn.declaration = "lib::other";
    auto translated = exceptions->status_only(fn, {});
    check(translated && !translated->status_only, "exceptions are translated by default");
    check(!ExceptionResolver::make({"lib::h#function=reporting:never"}, {}).has_value(),
          "an unknown reporting mode is refused");
}

static PointerSite site_of(const char *declaration) {
    PointerSite s;
    s.declaration = declaration;
    s.instance = "t.h:1";
    s.parameter = "p";
    s.where = "parameter 'p'";
    s.parameters = {"p", "n"};
    s.self_index = 0;
    s.top_level_parameter = true;
    s.pointee_const = true;
    return s;
}

static std::string why_not(PointerContractResolver &rules, const PointerSite &site,
               const char *inline_facts = "") {
    auto resolved = rules.resolve_pointer(site, *parse_pointer_facts(inline_facts));
    return resolved ? "" : resolved.error();
}

static void rules_checks() {
    check(!PointerContractResolver::make({{}, {"no-arrow: param.const"}, RuleProfile::Modern})
           .has_value(),
          "a rule needs =>");
    check(!PointerContractResolver::make(
           {{}, {"r: param.name == 'n' => extent:one"}, RuleProfile::Modern})
           .has_value(),
          "there is no field for a parameter's name");
    check(!PointerContractResolver::make(
           {{}, {"r: function.name == 'f' => extent:one"}, RuleProfile::Modern})
           .has_value(),
          "nor for a function's name");
    check(!PointerContractResolver::make(
           {{}, {"r: function.kind == 'banana' => extent:one"}, RuleProfile::Modern})
           .has_value(),
          "a value must be one the field has");
    check(!PointerContractResolver::make(
           {{}, {"r: param.const == 'true' => extent:one"}, RuleProfile::Modern})
           .has_value(),
          "a boolean is not compared");
    check(!PointerContractResolver::make({{}, {"r: param.const => "}, RuleProfile::Modern})
           .has_value(),
          "a rule must state a fact");

    auto modern = PointerContractResolver::make({});
    check(modern.has_value(), "the modern profile loads");
    PointerSite free_function = site_of("t::f");
    check(why_not(*modern, free_function).empty(),
          "a free function's pointer is one object, bound for the call");
    free_function.next_is_integer = true;
    check(why_not(*modern, free_function).find("missing pointer fact 'extent'") !=
          std::string::npos,
          "a pointer followed by an integer type is a candidate buffer: the "
          "extent stays open");
    PointerSite method = site_of("t::C::m");
    method.function = FunctionClass::Method;
    method.has_object = true;
    check(why_not(*modern, method).find("missing pointer fact 'lifetime'") != std::string::npos,
          "a method with no visible body is not assumed to leave the pointer "
          "alone");
    method.evidence.body_visible = true;
    method.evidence.only_read = true;
    check(why_not(*modern, method).empty(),
          "a visible body that only reads it proves a call-scoped lifetime");
    method.evidence = {};
    method.evidence.stored_into_member = true;
    auto stored = modern->resolve_pointer(method, {});
    check(stored && stored->lifetime == Lifetime::Object &&
          stored->decided_by == RepresentationSource::Inferred,
          "a body that stores it in a member is evidence for object lifetime");
    method.evidence = {};
    method.evidence.captured = Lifetime::Program;
    stored = modern->resolve_pointer(method, {});
    check(stored && stored->lifetime == Lifetime::Program,
          "lifetime_capture_by(global) is program lifetime");
    PointerSite escaping = site_of("t::g");
    escaping.evidence.body_visible = true;
    escaping.evidence.escapes = true;
    check(why_not(*modern, escaping).find("missing pointer fact 'lifetime'") !=
          std::string::npos,
          "a free function whose body passes the pointer on is not assumed "
          "call-scoped");
    PointerSite nonnull = site_of("t::h");
    nonnull.evidence.nonnull = true;
    auto nn = modern->resolve_pointer(nonnull, {});
    check(nn && !nn->nullable, "_Nonnull makes it non-null");
    PointerSite nested = site_of("t::k");
    nested.pointee_const = false;
    nested.nested = true;
    nested.top_level_parameter = false;
    check(why_not(*modern, nested).find("missing pointer fact 'alias'") != std::string::npos,
          "aliasing is never conventional");

    auto none = PointerContractResolver::make({{}, {}, RuleProfile::None});
    check(why_not(*none, site_of("t::f")).find("missing pointer fact 'extent'") !=
          std::string::npos,
          "with no profile nothing is assumed");

    PointerSite plain_reference = site_of("t::reference");
    plain_reference.reference = true;
    auto deleted = PointerContractResolver::make(
        {{}, {"-modern/reference-call-scoped"}, RuleProfile::Modern});
    check(deleted &&
          why_not(*deleted, plain_reference).find("missing pointer fact 'lifetime'") !=
              std::string::npos,
          "-NAME deletes a built-in rule");
    auto replaced = PointerContractResolver::make(
        {{},
         {"modern/reference-call-scoped: param.form == 'reference' => lifetime:program"},
         RuleProfile::Modern});
    auto changed = replaced ? replaced->resolve_pointer(plain_reference, {})
                : std::unexpected(replaced.error());
    check(changed && changed->lifetime == Lifetime::Program &&
          mentions(changed->why, "modern/reference-call-scoped"),
          "a rule with a built-in's name replaces it");
    check(replaced && replaced->unused().empty(),
          "a replacement that answered a site is not reported");
    auto idle = PointerContractResolver::make(
        {{},
         {"modern/reference-call-scoped: param.form == 'reference' => lifetime:program"},
         RuleProfile::Modern});
    check(idle && idle->unused().size() == 1,
          "a replacement is a project rule, so it is reported when it answers nothing");
    auto missing = PointerContractResolver::make({{}, {"-no-such-rule"}, RuleProfile::Modern});
    check(!missing && missing.error().find("no built-in pointer rule named 'no-such-rule'") !=
                  std::string::npos,
          "deleting an unknown rule is an error");
    check(!PointerContractResolver::make(
          {{}, {"-modern/reference-call-scoped"}, RuleProfile::None}),
          "there is nothing to delete under the none profile");

    PointerSite reference_site = site_of("t::reference");
    reference_site.reference = true;
    auto raw_reference = modern->resolve_pointer(reference_site, {});
    check(raw_reference && raw_reference->lifetime == Lifetime::Call &&
          mentions(raw_reference->why, "modern/reference-call-scoped"),
          "modern records which rule sets the reference lifetime");
    check(mentions(why_not(*none, reference_site), "missing pointer fact 'lifetime'"),
          "none requires an explicit lifetime for references");
    check(mentions(why_not(*none, site_of("t::single"), "extent:one,lifetime:call"),
               "missing pointer fact 'nullable'"),
          "none requires nullability for single-value pointers");
    reference_site.pointee_const = false;
    check(mentions(why_not(*none, reference_site, "lifetime:call"),
               "missing pointer fact 'writable'"),
          "none requires mutability when the type permits writes");
    auto dependent = PointerContractResolver::make(
        {{},
         {"mine/non-null: resolved.extent == 'one' => nullable:false"},
         RuleProfile::Modern});
    auto single = dependent->resolve_pointer(site_of("t::single"), {});
    check(single && !single->nullable && mentions(single->why, "mine/non-null"),
          "a project rule can use the resolved extent and override the nullability default");

    auto project =
        PointerContractResolver::make({{},
                       {"mine/buffers: param.form == 'pointer' => extent:3",
                        "mine/exact: declaration == 't::f' and param.form == "
                        "'pointer' => extent:one"},
                       RuleProfile::Modern});
    check(project.has_value(), "project rules load");
    auto exact = project->resolve_pointer(site_of("t::f"), {});
    check(exact && exact->extent == ExtentKind::One &&
          exact->decided_by == RepresentationSource::Config,
          "the more specific project rule wins, and is attributed to the "
          "configuration");
    auto broad = project->resolve_pointer(site_of("t::other"), {});
    check(broad && broad->extent == ExtentKind::Count && broad->count == 3,
          "a project rule beats the profile");
    auto tie = PointerContractResolver::make(
        {{},
         {"a: param.const => extent:one", "b: param.const => extent:2"},
         RuleProfile::None});
    check(tie && why_not(*tie, site_of("t::f")).find("equally specific and disagree") !=
             std::string::npos,
          "equally specific rules that disagree are an error naming the question");
    auto scoped = PointerContractResolver::make(
        {{},
         {"ns: in_namespace('lib::detail') => extent:one,nullable:true,lifetime:call"},
         RuleProfile::None});
    PointerSite in_scope = site_of("t::f");
    in_scope.scope = {"lib", "detail", "deeper"};
    check(scoped && scoped->resolve_pointer(in_scope, {}).has_value(),
          "in_namespace matches whole segments");
    PointerSite out_of_scope = site_of("t::f");
    out_of_scope.scope = {"lib", "details"};
    check(scoped && !scoped->resolve_pointer(out_of_scope, {}).has_value(),
          "and not a prefix of a segment");
    auto precedence = PointerContractResolver::make({{"t::f#p=extent:2,lifetime:call"},
                             {"r: param.const => extent:one"},
                             RuleProfile::None});
    auto stated =
        precedence->resolve_pointer(site_of("t::f"), *parse_pointer_facts("extent:4"));
    check(stated && stated->count == 4 && stated->decided_by == RepresentationSource::Inline,
          "inline beats config beats rules");
    check(precedence->unused().size() == 1,
          "a rule shadowed by a stronger source is reported as answering nothing");

    auto unused =
        PointerContractResolver::make({{"t::nowhere#p=extent:one"},
                       {"idle: param.form == 'reference' => nullable:true"},
                       RuleProfile::None});
    check(unused && unused->unused().size() == 2,
          "a contract and a project rule that matched nothing are reported");

    PointerSite handle = site_of("t::C::C");
    handle.pointee = PointeeClass::Class;
    handle.function = FunctionClass::Ctor;
    handle.has_object = true;
    handle.top_level_parameter = false;
    auto kept = modern->resolve_handle(handle, *parse_pointer_facts("lifetime:object"));
    check(kept && kept->lifetime == Lifetime::Object,
          "a constructor can keep a class pointer's object alive");
    handle.evidence.stored_into_member = true;
    kept = modern->resolve_handle(handle, {});
    check(kept && kept->lifetime == Lifetime::Object &&
          kept->reason.find("stores it in a member") != std::string::npos,
          "and a body that stores it says so");
    handle.evidence = {};
    check(!modern->resolve_handle(handle, {}).has_value(),
          "a constructor with no visible body is not assumed to leave it alone");
    handle.has_object = false;
    handle.function = FunctionClass::Free;
    auto forever = modern->resolve_handle(handle, *parse_pointer_facts("lifetime:program"));
    check(forever && forever->lifetime == Lifetime::Program,
          "a free function can keep it for the program");
    check(!modern->resolve_handle(handle, *parse_pointer_facts("lifetime:object")).has_value(),
          "but object lifetime needs an object");
    check(!modern->resolve_handle(handle, *parse_pointer_facts("extent:3,lifetime:call"))
           .has_value(),
          "a class pointer has no extent");
    handle.reference = true;
    auto reference = modern->resolve_handle(handle, {});
    check(reference && reference->lifetime == Lifetime::Call,
          "a class reference is bound for the call");
    check(!none->resolve_handle(handle, {}).has_value(),
          "a class reference needs a lifetime when defaults are disabled");
    handle.function = FunctionClass::Ctor;
    handle.has_object = true;
    handle.evidence.stored_into_member = true;
    reference = modern->resolve_handle(handle, {});
    check(reference && reference->lifetime == Lifetime::Call,
          "a reference copied into a member is not kept");
    handle.evidence.stored_by_address = true;
    reference = modern->resolve_handle(handle, {});
    check(reference && reference->lifetime == Lifetime::Object,
          "a reference bound to a reference member is kept");

    Model m;
    const int pointee = m.add_type(Kind::Scalar, "float", Dtype::F32);
    const int pointer = m.add_type(Kind::Pointer, "const float *", Dtype::I32, {pointee});
    m.e.types[static_cast<size_t>(pointer)].indirection = {};
    const int vec =
        m.add_type(Kind::Array, "std::vector<const float *>", Dtype::I32, {pointer});
    m.function("take", {}, {Model::use(vec)}, m.unit, "t.h", 7);
    auto asked = PointerContractResolver::make({});
    check(!asked->audit(m.e).has_value(), "a pointer nobody asked about fails the audit");
    const auto failure = asked->audit(m.e);
    check(!failure && failure.error().find("take") != std::string::npos &&
          failure.error().find("elem") != std::string::npos,
          "and the audit names the declaration and the path");
    asked->note_fixed(m.e.functions.back().qualified_name(), "t.h:7",
              m.e.functions.back().params[0].name, "elem");
    check(asked->audit(m.e).has_value(), "a recorded site passes");
}

static void directive_checks() {
    using Source = RepresentationSource;
    const auto rename = [](const std::string &name) {
        return Directive{DirectiveKey::Rename, "", name};
    };
    struct Test {
        std::string inline_name;
        std::string selector, value;
        std::string second_selector, second_value;
        std::string effective;
        Source by;
    };
    const Test cases[] = {
        {"local", "", "", "", "", "local", Source::Inline},
        {"local", "demo::*", "broad", "", "", "local", Source::Inline},
        {"local", "demo::?un", "one", "demo::r?n", "two", "local", Source::Inline},
        {"local", "demo::run", "exact", "demo::*", "broad", "exact", Source::Config},
        {"", "demo::*", "broad", "demo::r?n", "specific", "specific", Source::Config},
        {"", "demo::?un", "one", "demo::r?n", "two", "", Source::Config},
        {"", "demo::?un", "one", "demo::r?n", "one", "one", Source::Config},
        {"", "demo::?un", "one", "elsewhere::*", "unused", "one", Source::Config},
    };
    for (const Test &test : cases) {
        std::vector<Directive> inlines;
        std::vector<DirectiveRule> rules;
        if (!test.inline_name.empty()) {
            inlines.push_back(rename(test.inline_name));
        }

        if (!test.selector.empty()) {
            rules.push_back({test.selector, {rename(test.value)}, "first rule"});
        }

        if (!test.second_selector.empty()) {
            rules.push_back(
                {test.second_selector, {rename(test.second_value)}, "second rule"});
        }

        for (int order = 0; order < 2; ++order) {
            const auto actual = resolve_directives("demo::run", inlines, rules);
            if (test.effective.empty()) {
                check(!actual && actual.error().contains("first rule") &&
                      actual.error().contains("second rule"),
                      "equal-specificity rules conflict, with both sources");
            } else {
                const DirectiveSite site{DirectiveKey::Rename, ""};
                check(actual && actual->contains(site) &&
                      actual->at(site).value == test.effective &&
                      actual->at(site).by == test.by,
                      "directive specificity and source precedence");
            }

            std::ranges::reverse(rules);
        }
    }

    auto result = resolve_directives(
        "f", {*parse_directive("nullable.return=false"), *parse_directive("nullable=true")},
        {});
    check(!result && result.error().contains("conflicting xport nullable"),
          "result aliases denote the same site");
}

int main() {
    directive_checks();
    engine_checks();
    contract_property_checks();
    callback_checks();
    ownership_checks();
    parameter_contract_checks();
    rules_checks();
    pointer_checks();
    tar_checks();
    symbol_checks();
    overload_order_checks();
    select_checks();
    class_select_checks();
    inference_table();
    gad_checks();
    sharing_checks();
    config_checks();
    shim_checks();
    exception_checks();
    if (failures == 0) {
        std::printf("ok: cxx frontend units\n");
    }

    return failures == 0 ? 0 : 1;
}
