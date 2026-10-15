#include "emission/plan.hpp"

#include <algorithm>
#include <cctype>
#include <set>
#include <unordered_map>

#include "emission/shim_emit.hpp"
#include "emission/symbol.hpp"

namespace xport {

std::string shim_header_name(const std::string &library) { return "xp_" + library + ".h"; }

bool needs_release(Kind kind) {
    return kind == Kind::String || kind == Kind::Struct || kind == Kind::Optional ||
           kind == Kind::Variant || kind == Kind::Tuple || kind == Kind::Array ||
           kind == Kind::Accessor || kind == Kind::Pointer;
}

namespace {

bool c_identifier(const std::string &s) {
    if (s.empty() || std::isdigit(static_cast<unsigned char>(s[0]))) {
        return false;
    }

    for (unsigned char c : s) {
        if (!std::isalnum(c) && c != '_') {
            return false;
        }
    }

    return true;
}

// The words C reserves that C++ does not, so a C++ field called one of them
// cannot be a C struct member.
bool c_keyword(const std::string &s) {
    static const std::set<std::string> words = {
        "restrict",	 "_Bool",	   "_Complex",	    "_Imaginary", "_Atomic",  "_Generic",
        "_Noreturn", "_Static_assert", "_Thread_local", "_Alignas",	  "_Alignof", "register",
        "auto",	 "signed",	   "extern",	    "union",	  "typedef"};
    return words.contains(s);
}

std::expected<void, std::string> resolve_conversions(const Options &options,
                             const Extraction &model, Plan &plan) {
    for (const auto &name : options.identity_types) {
        if (std::ranges::find(options.value_types, name) != options.value_types.end()) {
            return std::unexpected(name +
                           ": configured as both a value and an identity type");
        }

        if (std::ranges::none_of(model.classes, [&](const auto &cls) {
                return cls.qualified_name() == name || cls.cxx == "::" + name;
            })) {
            return std::unexpected("frontend.cxx.identity_types: no eligible class " +
                           name);
        }
    }

    for (const auto &name : options.value_types) {
        if (std::ranges::none_of(model.structs, [&](const auto &record) {
                return record.cxx == "::" + name;
            })) {
            return std::unexpected("frontend.cxx.value_types: no eligible aggregate " +
                           name);
        }
    }

    plan.conversions.resize(model.functions.size());
    std::set<std::string> owners;
    for (const ValueProjection &projection : options.value_projections) {
        const auto cls = std::ranges::find_if(model.classes, [&](const auto &c) {
            return c.qualified_name() == projection.owner ||
                   c.cxx == "::" + projection.owner;
        });
        if (cls == model.classes.end() || !owners.insert(projection.owner).second) {
            return std::unexpected("frontend.cxx.value_projections: expected one "
                           "projection for a known handle " +
                           projection.owner);
        }

        const auto owner = static_cast<size_t>(cls - model.classes.begin());
        auto type_of = [&](const TypeUse &use) -> const Type & {
            return model.types[static_cast<size_t>(use.type)];
        };
        auto is_owner = [&](const TypeUse &use) {
            const Type &type = type_of(use);
            return type.kind == Kind::Class && static_cast<size_t>(type.decl) == owner;
        };
        auto find = [&](const std::string &name, auto matches) -> std::optional<size_t> {
            const auto fn =
                std::ranges::find_if(model.functions, [&](const Function &f) {
                    return (f.qualified_name() == name ||
                        f.native_qualified_name == name) &&
                       matches(f);
                });
            if (fn == model.functions.end()) {
                return std::nullopt;
            }

            const auto index = static_cast<size_t>(fn - model.functions.begin());
            return plan.conversions[index] ? std::nullopt : std::optional(index);
        };
        const auto extract = find(projection.extract, [&](const Function &f) {
            if (f.ret.form != Form::Value || type_of(f.ret).kind != Kind::Struct) {
                return false;
            }

            if (f.kind == FunctionKind::Method) {
                return f.const_method && static_cast<size_t>(f.owner) == owner &&
                       f.params.empty();
            }

            return f.kind == FunctionKind::Free && f.params.size() == 1 &&
                   f.params[0].use.form == Form::ConstLRef && is_owner(f.params[0].use);
        });
        if (!extract) {
            return std::unexpected(
                projection.extract +
                ": expected a const extractor of a struct value for " +
                projection.owner);
        }

        plan.conversions[*extract] = Plan::Conversion{owner, Plan::ConversionKind::Extract};
        if (projection.reconstruct) {
            const int value_type = model.functions[*extract].ret.type;
            const auto reconstruct =
                find(*projection.reconstruct, [&](const Function &f) {
                    return f.kind == FunctionKind::Free && f.params.size() == 1 &&
                       f.params[0].use.type == value_type &&
                       (f.params[0].use.form == Form::Value ||
                        f.params[0].use.form == Form::ConstLRef) &&
                       is_owner(f.ret) &&
                       (f.ret.form == Form::Value ||
                        f.ret.form == Form::UniquePtr);
                });
            if (!reconstruct) {
                return std::unexpected(*projection.reconstruct +
                               ": expected a factory taking the projected "
                               "value and returning an owned " +
                               projection.owner);
            }

            plan.conversions[*reconstruct] =
                Plan::Conversion{owner, Plan::ConversionKind::Reconstruct};
        }
    }

    return {};
}

class Planner {
    const Options &options_;
    const Extraction &model_;
    Plan &plan_;
    std::unordered_map<std::string, int> by_key_;
    std::unordered_map<Kind, int> counters_;
    std::string error_;

    std::string counted(const char *prefix, Kind kind) {
        return "xp_" + options_.library + "__" + prefix + std::to_string(counters_[kind]++);
    }

public:
    Planner(const Options &options, const Extraction &model, Plan &plan)
        : options_(options), model_(model), plan_(plan) {}

    const std::string &error() const { return error_; }

    int unit() {
        if (auto it = by_key_.find("unit"); it != by_key_.end()) {
            return it->second;
        }

        GadType g;
        g.kind = Kind::Unit;
        g.display = "void";
        g.c_name = "void";
        plan_.types.push_back(std::move(g));
        by_key_["unit"] = static_cast<int>(plan_.types.size()) - 1;
        return by_key_["unit"];
    }

    int use(int model_type) {
        int &slot = plan_.gad_of[static_cast<size_t>(model_type)];
        if (slot >= 0) {
            return slot;
        }

        const Type &t = model_.types[static_cast<size_t>(model_type)];
        GadType g;
        g.kind = t.kind;
        g.dtype = t.dtype;
        g.decl = t.decl;
        g.display = t.display;
        std::string key;
        switch (t.kind) {
        case Kind::Unit:
            g.display = "void";
            g.c_name = "void";
            key = "unit";
            break;
        case Kind::Scalar:
            g.display = dtype_name(t.dtype);
            g.c_name = c_type(t.dtype);
            key = std::string("s:") + dtype_name(t.dtype);
            break;
        case Kind::String:
            g.display = "string";
            g.c_name = "xp_str";
            key = "str";
            break;
        case Kind::Enum:
            g.c_name = "int64_t";
            key = "e:" + std::to_string(t.decl);
            break;
        case Kind::Class: {
            g.c_name = t.callback_handle == CallbackHandleForm::BorrowedResult
                       ? "xp_callback_borrowed"
                   : t.callback_handle ? "xp_callback_handle"
                   : t.value_handle    ? "xp_value_handle"
                               : "xp_handle";
            key = g.c_name + ":" + std::to_string(t.decl);
            break;
        }
        case Kind::Struct: {
            const StructDecl &s = model_.structs[static_cast<size_t>(t.decl)];
            for (const Field &f : s.fields) {
                if (!c_identifier(f.name) || c_keyword(f.name)) {
                    error_ = "field " + s.cxx.substr(2) + "::" + f.name +
                         " is not a valid C member name";
                    return -1;
                }

                const int id = use(f.type);
                if (id < 0) {
                    return -1;
                }

                g.fields.emplace_back(f.name, id);
            }

            g.c_name = struct_c_name(options_.library, s);
            key = "st:" + std::to_string(t.decl);
            break;
        }
        case Kind::Array:
        case Kind::Accessor: {
            const int element = use(t.args[0]);
            if (element < 0) {
                return -1;
            }

            g.args.push_back(element);
            g.extent = t.extent;
            g.c_name = t.kind == Kind::Array ? "xp_array" : "xp_accessor";
            key = g.c_name + ":" + std::to_string(element) + ":" +
                  (t.extent ? std::to_string(*t.extent) : "dynamic");
            break;
        }
        case Kind::Pointer: {
            // A pointer to one value crosses as the optional descriptor; a buffer as
            // a collection.
            const int pointee = use(t.args[0]);
            if (pointee < 0) {
                return -1;
            }

            g.args.push_back(pointee);
            g.indirection = t.indirection;
            g.display = "pointer";
            if (t.callback_inout) {
                g.c_name = "xp_callback_inout";
            } else if (t.indirection.extent == ExtentKind::One) {
                g.c_name = counted("opt",
                           Kind::Optional); // shares Optional numbering
            } else {
                g.c_name = "xp_array";
            }

            key = (t.callback_inout ? "cbref:" : "p:") + std::to_string(pointee) + ":" +
                  t.indirection.key();
            break;
        }
        case Kind::Callback:
            g.c_name = "xp_callback";
            key = "callback:";
            for (int arg : t.args) {
                const int id = use(arg);
                if (id < 0) {
                    return -1;
                }

                g.args.push_back(id);
                key += std::to_string(id) + ",";
            }

            break;
        case Kind::Optional:
        case Kind::Variant:
        case Kind::Tuple: {
            key = t.kind == Kind::Optional	? "o:"
                  : t.kind == Kind::Variant ? "v:"
                            : "t:";
            for (int arg : t.args) {
                const int id = use(arg);
                if (id < 0) {
                    return -1;
                }

                g.args.push_back(id);
                key += std::to_string(id) + ",";
            }

            g.display = t.kind == Kind::Optional  ? "optional"
                    : t.kind == Kind::Variant ? "variant"
                                  : "tuple";
            g.c_name = counted(t.kind == Kind::Optional  ? "opt"
                       : t.kind == Kind::Variant ? "var"
                                     : "tup",
                       t.kind);
            break;
        }
        }

        if (auto it = by_key_.find(key); it != by_key_.end()) {
            if (t.kind == Kind::Optional || t.kind == Kind::Variant ||
                t.kind == Kind::Tuple ||
                (t.kind == Kind::Pointer && !t.callback_inout &&
                 t.indirection.extent == ExtentKind::One)) {
                counters_[t.kind == Kind::Pointer
                          ? Kind::Optional
                          : t.kind]--; // the counted name was not used
            }

            plan_.gad_of[static_cast<size_t>(model_type)] = it->second;
            return it->second;
        }

        plan_.types.push_back(std::move(g));
        const int id = static_cast<int>(plan_.types.size()) - 1;
        by_key_[key] = id;
        plan_.gad_of[static_cast<size_t>(model_type)] = id;
        return id;
    }
};

} // namespace

std::expected<Plan, std::string> make_plan(const Options &options, const Selection &selection) {
    Plan plan;
    plan.options = &options;
    plan.selection = &selection;
    const Extraction &model = selection.model;
    plan.gad_of.assign(model.types.size(), -1);
    Planner planner(options, model, plan);
    auto type_id = [&](int model_type) { return planner.use(model_type); };
    for (const Function &f : model.functions) {
        for (const Parameter &p : f.params) {
            if (type_id(p.use.type) < 0) {
                return std::unexpected(planner.error());
            }
        }

        if (type_id(f.ret.type) < 0) {
            return std::unexpected(planner.error());
        }
    }

    // every registered class, struct and enum is part of the API even when only a
    // skipped function used it
    plan.class_gad_type.assign(model.classes.size(), -1);
    for (size_t i = 0; i < model.types.size(); i++) {
        const Type &t = model.types[i];
        if (t.kind == Kind::Class || t.kind == Kind::Struct || t.kind == Kind::Enum) {
            const int id = type_id(static_cast<int>(i));
            if (id < 0) {
                return std::unexpected(planner.error());
            }

            if (t.kind == Kind::Class) {
                plan.class_gad_type[static_cast<size_t>(t.decl)] = id;
            }
        }
    }

    plan.unit_gad = planner.unit();
    if (auto conversions = resolve_conversions(options, model, plan); !conversions) {
        return std::unexpected(conversions.error());
    }

    std::unordered_map<std::string, size_t> counts;
    for (const Function &f : model.functions) {
        ++counts[shim_symbol(options.library, model, f)];
    }

    std::set<std::string> seen;
    for (const Function &f : model.functions) {
        const std::string symbol = shim_symbol(options.library, model, f);
        plan.symbols.push_back(
            counts[symbol] > 1 ? shim_symbol(options.library, model, f, true) : symbol);
        if (!seen.insert(plan.symbols.back()).second) {
            return std::unexpected("two functions map to the shim symbol " +
                           plan.symbols.back());
        }
    }

    for (const ClassDecl &c : model.classes) {
        plan.type_symbols.push_back(type_symbol(options.library, c));
        std::string release = "xp_" + options.library + "__";
        for (const std::string &s : c.scope) {
            release += s + "_";
        }

        plan.release_symbols.push_back(release + c.name + "__release");
        for (const std::string &symbol :
             {plan.type_symbols.back(), plan.release_symbols.back()}) {
            if (!seen.insert(symbol).second) {
                return std::unexpected("two classes map to the shim symbol " +
                               symbol);
            }
        }
    }

    return plan;
}

} // namespace xport
