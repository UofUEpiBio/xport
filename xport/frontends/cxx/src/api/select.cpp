#include "api/select.hpp"

#include <algorithm>
#include <set>

#include "paths.hpp"

namespace xport {

namespace {

bool excluded(const Function &f, const std::vector<std::string> &namespaces) {
    return std::ranges::any_of(
        f.scope, [&](const std::string &s) { return std::ranges::contains(namespaces, s); });
}

} // namespace

Selection select(const Options &options, Extraction in) {
    Selection out;
    Extraction &model = out.model;
    model.types = std::move(in.types);
    model.enums = std::move(in.enums);
    model.structs = std::move(in.structs);
    model.classes = std::move(in.classes);
    model.skipped = std::move(in.skipped);
    model.warnings = std::move(in.warnings);

    std::vector<Function> kept;
    for (Function &f : in.functions) {
        if (f.owner < 0 && f.kind == FunctionKind::Free) {
            if (excluded(f, options.exclude_namespaces)) {
                model.skipped.push_back({f.qualified_name(), f.where.file,
                             f.where.line, "in an excluded namespace",
                             true});

                continue;
            }

            if (!relative_to_roots(f.where.file, options.include_roots)) {
                model.skipped.push_back(
                    {f.qualified_name(), f.where.file, f.where.line,
                     "declared outside the include roots", true});

                continue;
            }
        }

        kept.push_back(std::move(f));
    }

    std::set<std::string> method_names; // class qualified name + "::" + name
    for (size_t i = 0; i < kept.size(); i++) {
        if (kept[i].kind == FunctionKind::Method) {
            method_names.insert(kept[i].qualified_name());
        }
    }

    std::set<size_t> dropped;
    for (size_t i = 0; i < kept.size(); i++) {
        const Function &f = kept[i];
        if ((f.kind == FunctionKind::Getter || f.kind == FunctionKind::Setter) &&
            method_names.contains(f.qualified_name())) {
            model.skipped.push_back({f.qualified_name(), f.where.file, f.where.line,
                         "a field and a method have the same name"});
            dropped.insert(i);
        }
    }

    for (size_t i = 0; i < kept.size(); i++) {
        if (!dropped.contains(i)) {
            model.functions.push_back(std::move(kept[i]));
        }
    }

    // Free functions (and static methods) by name, then each class's members in
    // declaration order.
    std::ranges::stable_sort(model.functions, [&](const Function &a, const Function &b) {
        const auto key = [&](const Function &f) {
            return f.owner < 0
                   ? std::pair<std::string, std::string>("", f.qualified_name())
                   : std::pair<std::string, std::string>(
                     model.classes[static_cast<size_t>(f.owner)]
                         .qualified_name(),
                     "");
        };
        return key(a) < key(b);
    });

    std::set<std::string> includes;
    auto include = [&](const Location &where) {
        if (auto relative = relative_to_roots(where.file, options.include_roots)) {
            includes.insert(*relative);
        }
    };

    for (const Function &f : model.functions) {
        include(f.where);
    }

    for (const ClassDecl &c : model.classes) {
        include(c.where);
    }

    for (const StructDecl &s : model.structs) {
        include(s.where);
    }

    for (const EnumDecl &e : model.enums) {
        include(e.where);
    }

    out.includes.assign(includes.begin(), includes.end());
    return out;
}

} // namespace xport
