#include "contracts/engine.hpp"

#include "contracts/parse.hpp"

#include <algorithm>

namespace xport::contracts {

namespace {

struct Reading {
    const Site &site;
    const FactSet &resolved; // the facts resolved so far, over what the type establishes
};

Value read_field(const std::string &name, const Reading &at) {
    if (name.starts_with(resolved_prefix)) {
        const auto found =
            at.resolved.find(name.substr(std::string_view(resolved_prefix).size()));
        if (found == at.resolved.end()) {
            return {};
        }

        if (const auto *text = std::get_if<std::string>(&found->second)) {
            return Value{tag_of(*text)};
        }

        return found->second;
    }

    const auto found = at.site.fields.find(name);
    return found == at.site.fields.end() ? Value{} : found->second;
}

bool in_namespace(const std::string &prefix, const std::vector<std::string> &scope) {
    std::vector<std::string> wanted;
    size_t start = 0;
    for (;;) {
        const size_t at = prefix.find("::", start);
        wanted.push_back(prefix.substr(start, at == std::string::npos ? at : at - start));
        if (at == std::string::npos) {
            break;
        }

        start = at + 2;
    }

    return wanted.size() <= scope.size() &&
           std::equal(wanted.begin(), wanted.end(), scope.begin());
}

bool holds(const Node &n, const Reading &at) {
    switch (n.kind) {
    case Node::Kind::And:
        return holds(*n.left, at) && holds(*n.right, at);
    case Node::Kind::Or:
        return holds(*n.left, at) || holds(*n.right, at);
    case Node::Kind::Not:
        return !holds(*n.left, at);
    case Node::Kind::Bool:
        return read_field(n.field, at) == Value{true};
    case Node::Kind::Eq:
        return read_field(n.field, at) == n.values[0];
    case Node::Kind::Ne:
        return read_field(n.field, at) != n.values[0];
    case Node::Kind::In:
        return std::ranges::contains(n.values, read_field(n.field, at));
    case Node::Kind::Namespace:
        return in_namespace(std::get<std::string>(n.values[0]), at.site.scope);
    }

    return false;
}

struct Rule : ParsedRule {
    Tier tier = Tier::Profile;
    bool used = false;
};

} // namespace

std::string tag_of(std::string_view text) { return std::string(text.substr(0, text.find(':'))); }

std::string stated_by(const Origin &origin) {
    switch (origin.kind) {
    case Origin::Kind::Explicit:
        return origin.source == "directive" ? std::string() : origin.source;
    case Origin::Kind::ProjectRule:
        return "rule " + origin.source;
    default:
        return {};
    }
}

void overlay(FactSet &base, const FactSet &stronger) {
    for (const auto &[name, value] : stronger) {
        base[name] = value;
    }
}

struct Engine::Impl {
    Schema schema;
    FieldTable fields;
    std::vector<Rule> rules;
    std::vector<std::string> order;

    const FactDef *fact(const std::string &name) const { return find_fact(schema, name); }

    void register_fields() {
        fields.clear();
        for (const FieldDef &field : schema.fields) {
            fields[field.name] = field;
        }

        for (const FactDef &def : schema.facts) {
            if (!def.rules_may_set) {
                continue;
            }

            FieldDef field;
            field.name = resolved_prefix + def.name;
            switch (def.type) {
            case ValueType::Bool:
                field.type = ValueType::Bool;
                break;
            case ValueType::Choice:
                field.type = ValueType::Choice;
                for (const std::string &tag : def.tags) {
                    field.choices.push_back({tag, Value{tag}});
                }

                break;
            case ValueType::Text:
                field.type = ValueType::Text;
                break;
            }

            fields[field.name] = std::move(field);
        }
    }

    std::expected<std::vector<std::string>, std::string>
    sorted(const std::vector<Rule> &with_rules) const {
        std::unordered_map<std::string, std::set<std::string>> after;
        std::unordered_map<std::string, std::string> why;
        for (const FactDef &def : schema.facts) {
            after[def.name];
            for (const std::string &dependency : def.depends_on) {
                if (fact(dependency) == nullptr) {
                    return std::unexpected("fact '" + def.name +
                                   "' depends on unknown fact '" +
                                   dependency + "'");
                }

                after[def.name].insert(dependency);
            }
        }

        for (const Rule &rule : with_rules) {
            for (const auto &[name, value] : rule.facts) {
                (void)value;
                for (const std::string &read : rule.reads) {
                    after[name].insert(read);
                    if (name == read) {
                        return std::unexpected(
                            "rule '" + rule.name + "' sets " + name +
                            " from its own resolution: " + name + " -> " +
                            name);
                    }
                }
            }
        }

        std::vector<std::string> out;
        std::set<std::string> placed;
        while (out.size() < schema.facts.size()) {
            bool progress = false;
            for (const FactDef &def : schema.facts) {
                if (placed.contains(def.name) ||
                    !std::ranges::all_of(
                    after[def.name],
                    [&](const std::string &d) { return placed.contains(d); })) {
                    continue;
                }

                out.push_back(def.name);
                placed.insert(def.name);
                progress = true;
                break;
            }

            if (!progress) {
                return std::unexpected("contract fact dependencies are cyclic: " +
                               cycle_through(after, placed));
            }
        }

        return out;
    }

    std::string
    cycle_through(const std::unordered_map<std::string, std::set<std::string>> &after,
              const std::set<std::string> &placed) const {
        std::string start;
        for (const FactDef &def : schema.facts) {
            if (!placed.contains(def.name)) {
                start = def.name;
                break;
            }
        }

        std::vector<std::string> path{start};
        std::string at = start;
        for (size_t step = 0; step <= after.size(); step++) {
            std::string next;
            for (const std::string &d : after.at(at)) {
                if (!placed.contains(d)) {
                    next = d;
                    break;
                }
            }

            path.push_back(next);
            if (std::ranges::count(path, next) > 1) {
                const auto first = std::ranges::find(path, next);
                return join({first, path.end()}, " -> ");
            }

            at = next;
        }

        return join(path, " -> ");
    }

    std::string noun() const { return schema.noun; }

    std::expected<std::optional<const Rule *>, std::string>
    from_rules(const std::string &name, const Site &site, const FactSet &effective) {
        for (const Tier tier : {Tier::Project, Tier::Profile}) {
            std::vector<Rule *> hits;
            size_t best = 0;
            for (Rule &rule : rules) {
                if (rule.tier == tier && rule.facts.contains(name) &&
                    holds(*rule.when, {site, effective})) {
                    hits.push_back(&rule);
                    best = std::max(best, rule.specificity);
                }
            }

            std::erase_if(hits, [&](Rule *rule) { return rule->specificity != best; });
            if (hits.empty()) {
                continue;
            }

            for (Rule *rule : hits) {
                if (rule->facts.at(name) != hits[0]->facts.at(name)) {
                    return std::unexpected(
                        site.where + ": rules '" + hits[0]->name + "' and '" +
                        rule->name +
                        "' are equally specific and disagree about " + name);
                }
            }

            for (Rule *rule : hits) {
                rule->used = true;
            }

            return hits[0];
        }

        return std::optional<const Rule *>{};
    }
};

Engine::Engine(std::unique_ptr<Impl> impl) : impl_(std::move(impl)) {}
Engine::Engine(Engine &&) noexcept = default;
Engine &Engine::operator=(Engine &&) noexcept = default;
Engine::~Engine() = default;

std::expected<Engine, std::string> Engine::make(Schema schema) {
    auto impl = std::make_unique<Impl>();
    impl->schema = std::move(schema);
    std::set<std::string> names;
    for (const FactDef &def : impl->schema.facts) {
        if (!names.insert(def.name).second) {
            return std::unexpected("fact '" + def.name + "' is defined twice");
        }
    }

    impl->register_fields();
    auto order = impl->sorted({});
    if (!order) {
        return std::unexpected(order.error());
    }

    impl->order = std::move(*order);
    return Engine(std::move(impl));
}

std::expected<FactSet, std::string> Engine::parse_facts(std::string_view text) const {
    return parse_fact_list(impl_->schema, text);
}

std::expected<void, std::string> Engine::add_rules(Tier tier,
                           const std::vector<std::string> &entries) {
    std::vector<Rule> added;
    for (const std::string &entry : entries) {
        auto parsed = parse_rule(impl_->schema, impl_->fields, entry);
        if (!parsed) {
            return std::unexpected(parsed.error());
        }

        Rule rule;
        static_cast<ParsedRule &>(rule) = std::move(*parsed);
        rule.tier = tier;
        added.push_back(std::move(rule));
    }

    std::vector<Rule> all = impl_->rules;
    all.insert(all.end(), added.begin(), added.end());
    auto order = impl_->sorted(all);
    if (!order) {
        return std::unexpected(order.error());
    }

    impl_->rules = std::move(all);
    impl_->order = std::move(*order);
    return {};
}

std::expected<void, std::string> Engine::load_rules(RuleProfile profile,
                            const std::vector<std::string> &conventions,
                            const std::vector<std::string> &entries) {
    if (profile == RuleProfile::Modern) {
        if (auto added = add_rules(Tier::Profile, conventions); !added) {
            return std::unexpected("internal: the built-in " + impl_->noun() +
                           " conventions: " + added.error());
        }
    }

    const auto builtin = [&](const std::string &name) {
        return std::ranges::any_of(impl_->rules, [&](const Rule &rule) {
            return rule.tier == Tier::Profile && rule.name == name;
        });
    };
    const auto drop = [&](const std::string &name) {
        std::erase_if(impl_->rules, [&](const Rule &rule) {
            return rule.tier == Tier::Profile && rule.name == name;
        });
    };

    std::vector<std::string> project;
    for (const std::string &raw : entries) {
        const RuleEntry entry = parse_rule_entry(raw);
        if (entry.kind == RuleEntry::Kind::Delete) {
            if (!builtin(entry.name)) {
                return std::unexpected(
                    "'" + entry.text + "': there is no built-in " + impl_->noun() +
                    " rule named '" + entry.name + "' to delete" +
                    (profile == RuleProfile::None ? " (the profile is none)" : ""));
            }

            drop(entry.name);
            continue;
        }

        // A rule that reuses a built-in's name takes its place, as the user's own rule.
        drop(entry.name);
        project.push_back(entry.text);
    }

    // Deleting a rule only removes dependencies, so the stored order stays valid; recompute it
    // so it stays minimal.
    if (auto order = impl_->sorted(impl_->rules); order) {
        impl_->order = std::move(*order);
    }

    return add_rules(Tier::Project, project);
}

std::expected<Resolution, std::string>
Engine::resolve(const Site &site, const std::vector<Layer> &layers, const Request &request) {
    Impl &m = *impl_;
    Resolution out;
    for (const Layer &layer : layers) {
        for (const auto &[name, value] : layer.facts) {
            if (!out.facts.contains(name)) {
                out.facts[name] = value;
                out.origins[name] = {Origin::Kind::Explicit, layer.source};
            }
        }
    }

    const auto effective_now = [&] {
        FactSet effective = site.inherent;
        overlay(effective, out.facts);
        return effective;
    };

    for (const std::string &name : m.order) {
        const FactDef &def = *m.fact(name);
        if (out.facts.contains(name) || !def.rules_may_set ||
            (request.only && !request.only->contains(name)) ||
            (def.asked && !def.asked(site))) {
            continue;
        }

        if (const auto stated = site.evidence.find(name); stated != site.evidence.end()) {
            out.facts[name] = stated->second.value;
            out.origins[name] = {Origin::Kind::Evidence, stated->second.source};
            out.reasons.push_back(name + " from " + stated->second.source);
            continue;
        }

        auto hit = m.from_rules(name, site, effective_now());
        if (!hit) {
            return std::unexpected(hit.error());
        }

        if (*hit) {
            const Rule &rule = ***hit;
            out.facts[name] = rule.facts.at(name);
            out.origins[name] = {rule.tier == Tier::Project ? Origin::Kind::ProjectRule
                                    : Origin::Kind::ProfileRule,
                         rule.name};
            out.project_rule |= rule.tier == Tier::Project;
            out.reasons.push_back(name + " from rule " + rule.name);
        }
    }

    out.effective = effective_now();
    if (!request.validate) {
        return out;
    }

    // What is stated must be coherent before what is missing is asked for.
    for (const ConstraintDef &constraint : m.schema.constraints) {
        if (auto complaint = constraint.check(site, out.effective, out.origins)) {
            return std::unexpected(site.where + ": " + *complaint);
        }
    }

    for (const std::string &name : m.order) {
        const FactDef &def = *m.fact(name);
        const auto found = out.effective.find(name);
        const bool known = found != out.effective.end() &&
                   !std::holds_alternative<std::monostate>(found->second);
        if (!known && def.required && def.required(site, out.effective)) {
            return std::unexpected(
                site.where + ": " +
                (def.missing ? def.missing(site)
                     : "missing " + m.noun() + " fact '" + name + "'"));
        }
    }

    return out;
}

std::vector<std::string> Engine::unused_rules() const {
    std::vector<std::string> out;
    for (const Rule &rule : impl_->rules) {
        if (rule.tier == Tier::Project && !rule.used) {
            out.push_back(impl_->noun() + " rule '" + rule.name +
                      "' answered no question");
        }
    }

    return out;
}

const Schema &Engine::schema() const { return impl_->schema; }
const std::vector<std::string> &Engine::order() const { return impl_->order; }

std::expected<std::vector<Entry>, std::string>
parse_entries(const Engine &engine, const std::vector<std::string> &entries) {
    return parse_entry_list(engine.schema(), entries);
}

FactSet EntryTable::lookup(const std::string &declaration, const std::string &parameter,
               const std::string &path, bool &any) {
    FactSet out;
    for (size_t i = 0; i < entries_.size(); i++) {
        const Entry &entry = entries_[i];
        if (entry.declaration == declaration && entry.parameter == parameter &&
            entry.path == path) {
            overlay(out, entry.facts);
            used_[i] = true;
            any = true;
        }
    }

    return out;
}

std::vector<std::string> EntryTable::unused(const std::string &noun) const {
    std::vector<std::string> out;
    for (size_t i = 0; i < entries_.size(); i++) {
        if (!used_[i]) {
            const Entry &entry = entries_[i];
            out.push_back(noun + " fact for '" + entry.declaration + "' parameter '" +
                      entry.parameter +
                      (entry.path.empty() ? "" : "#" + entry.path) +
                      "' matched no " + noun);
        }
    }

    return out;
}

struct Client::Impl {
    Engine engine;
    EntryTable table;
    explicit Impl(Engine e) : engine(std::move(e)) {}
};

Client::Client(std::unique_ptr<Impl> impl) : impl_(std::move(impl)) {}
Client::Client(Client &&) noexcept = default;
Client &Client::operator=(Client &&) noexcept = default;
Client::~Client() = default;

std::expected<Client, std::string> Client::make(Schema schema, const Settings &settings,
                        const std::vector<std::string> &conventions) {
    auto engine = Engine::make(std::move(schema));
    if (!engine) {
        return std::unexpected("internal: the " + engine.error());
    }

    auto entries = parse_entries(*engine, settings.facts);
    if (!entries) {
        return std::unexpected(entries.error());
    }

    if (auto loaded = engine->load_rules(settings.profile, conventions, settings.rules);
        !loaded) {
        return std::unexpected(settings.rules_key + ": " + loaded.error());
    }

    auto impl = std::make_unique<Impl>(std::move(*engine));
    impl->table = EntryTable(std::move(*entries));
    return Client(std::move(impl));
}

std::expected<Resolution, std::string> Client::resolve(const Site &site, const FactSet &stated,
                               const Target &target,
                               const Request &request) {
    bool any = false;
    FactSet configured =
        impl_->table.lookup(target.declaration, target.parameter, target.path, any);
    const auto defined = [&](FactSet &facts) {
        std::erase_if(facts, [&](const auto &item) {
            return std::ranges::none_of(
                impl_->engine.schema().facts,
                [&](const FactDef &d) { return d.name == item.first; });
        });
    };
    FactSet own = stated;
    defined(own);
    return impl_->engine.resolve(
        site, {{"directive", std::move(own)}, {"config fact", std::move(configured)}}, request);
}

std::vector<std::string> Client::unused() const {
    std::vector<std::string> out = impl_->table.unused(impl_->engine.schema().noun);
    for (std::string &message : impl_->engine.unused_rules()) {
        out.push_back(std::move(message));
    }

    return out;
}

} // namespace xport::contracts
