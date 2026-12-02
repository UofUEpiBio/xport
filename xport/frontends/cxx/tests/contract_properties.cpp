#include <algorithm>
#include <map>
#include <set>

#include "api/form.hpp"
#include "api/vocabulary.hpp"
#include "check.hpp"
#include "consume/contract.hpp"
#include "contracts/typed.hpp"
#include "direction/contract.hpp"
#include "ownership/contract.hpp"
#include "pointer/contract.hpp"
#include "pointer/resolver.hpp"

using namespace xport;
using contracts::FactSet;
using contracts::Value;

namespace {

bool mentions(const std::string &text, const char *needle) {
    return text.find(needle) != std::string::npos;
}

std::vector<FactSet> fact_assignments(const contracts::Schema &schema,
                      const std::vector<std::string> &extra = {}) {
    auto engine = contracts::Engine::make(schema);
    std::vector<FactSet> out{{}};
    for (const contracts::FactDef &def : schema.facts) {
        if (!def.rules_may_set && def.name == "parent" && extra.empty()) {
            continue;
        }

        std::vector<std::string> texts;
        if (def.type == contracts::ValueType::Bool) {
            texts = {def.name + ":true", def.name + ":false"};
        }

        for (const std::string &tag : def.tags) {
            texts.push_back(def.name + ":" + tag);
        }

        for (const std::string &text : extra) {
            if (text.starts_with(def.name + ":")) {
                texts.push_back(text);
            }
        }

        std::vector<FactSet> values{{}};
        for (const std::string &text : texts) {
            if (auto parsed = engine->parse_facts(text)) {
                values.push_back(*parsed);
            }
        }

        std::vector<FactSet> next;
        for (const FactSet &base : out) {
            for (const FactSet &value : values) {
                FactSet merged = base;
                contracts::overlay(merged, value);
                next.push_back(std::move(merged));
            }
        }

        out = std::move(next);
    }

    return out;
}

struct Tally {
    std::map<std::string, int> fired, passed;
};

template <class S, class MakeSite>
void tally(const contracts::Schema &schema, const std::vector<S> &sites, MakeSite make_site,
       const std::vector<FactSet> &assignments, Tally &out) {
    for (const S &site : sites) {
        const contracts::Site engine_site = make_site(site);
        for (const FactSet &assignment : assignments) {
            FactSet facts = engine_site.inherent;
            contracts::overlay(facts, assignment);
            contracts::Origins origins;
            for (const auto &[name, value] : facts) {
                origins[name] = {contracts::Origin::Kind::Explicit, "test"};
            }

            for (const contracts::ConstraintDef &constraint : schema.constraints) {
                const bool complaint =
                    constraint.check(engine_site, facts, origins).has_value();
                (complaint ? out.fired : out.passed)[constraint.name]++;
            }
        }
    }
}

void check_names_and_liveness(const char *client, const contracts::Schema &schema,
                  const Tally &tally) {
    std::set<std::string> names;
    for (const contracts::ConstraintDef &constraint : schema.constraints) {
        check(!constraint.name.empty(), std::string(client) + ": a constraint has no name");
        check(names.insert(constraint.name).second,
              std::string(client) + ": constraint name repeats: " + constraint.name);
        const auto fired = tally.fired.find(constraint.name);
        const auto passed = tally.passed.find(constraint.name);
        check(fired != tally.fired.end(),
              std::string(client) + ": constraint never fires: " + constraint.name);
        check(passed != tally.passed.end(),
              std::string(client) + ": constraint never passes: " + constraint.name);
    }
}

std::vector<DirectionSite> direction_sites() {
    std::vector<DirectionSite> out;
    for (const FunctionKind function : contracts::values_of<FunctionKind>()) {
        for (const DirectionKind kind : contracts::values_of<DirectionKind>()) {
            for (const Form form : contracts::values_of<Form>()) {
                for (const bool writable : {false, true}) {
                    for (const bool buffer : {false, true}) {
                        for (const bool slot : {false, true}) {
                            for (const bool first : {false, true}) {
                                DirectionSite s;
                                s.where = "parameter 'x'";
                                s.function = function;
                                s.kind = kind;
                                s.form = form;
                                s.writable = writable;
                                s.buffer = buffer;
                                s.output_slot = slot;
                                s.written_first = first;
                                // A callable is never written, a
                                // collection always is, and only a
                                // writable single slot can be an
                                // output. A span is writable
                                // exactly when its elements are not
                                // const.
                                if ((kind ==
                                     DirectionKind::Callable &&
                                     writable) ||
                                    (kind == DirectionKind::
                                         Collection &&
                                     !writable) ||
                                    (kind == DirectionKind::Span &&
                                     !writable) ||
                                    (slot &&
                                     (!writable || buffer)) ||
                                    (first && !writable)) {
                                    continue;
                                }

                                out.push_back(s);
                                if (kind == DirectionKind::Span) {
                                    s.const_elements = true;
                                    s.writable = false;
                                    s.output_slot = false;
                                    s.written_first = false;
                                    out.push_back(s);
                                }
                            }
                        }
                    }
                }
            }
        }
    }

    return out;
}

std::vector<ConsumeSite> consume_sites() {
    std::vector<ConsumeSite> out;
    for (const FunctionKind function : contracts::values_of<FunctionKind>()) {
        for (const Form form : contracts::values_of<Form>()) {
            for (const bool copyable : {false, true}) {
                ConsumeSite s;
                s.where = "parameter 'x'";
                s.function = function;
                s.form = form;
                s.copyable = copyable;
                out.push_back(s);
            }
        }
    }

    return out;
}

std::vector<OwnershipSite> ownership_sites() {
    std::vector<OwnershipSite> out;
    for (const FunctionKind function : contracts::values_of<FunctionKind>()) {
        for (const Form form : contracts::values_of<Form>()) {
            for (const bool handle : {false, true}) {
                for (const bool vector : {false, true}) {
                    if (handle && vector) {
                        continue;
                    }

                    for (const Own native :
                         {traits_of(form).own, Own::Borrowed}) {
                        OwnershipSite s;
                        s.function = function;
                        s.has_receiver = function != FunctionKind::Free &&
                                 function != FunctionKind::Ctor;
                        s.form = form;
                        s.handle = handle;
                        s.borrowed_vector = vector;
                        s.native = vector ? Own::Borrowed : native;
                        s.candidates = {{"a", true, 0}, {"b", false, 1}};
                        out.push_back(s);
                    }
                }
            }
        }
    }

    return out;
}

PointerSite pointer_site(FunctionClass function, PointeeClass pointee) {
    PointerSite s;
    s.declaration = "t::f";
    s.instance = "t.h:1";
    s.parameter = "p";
    s.where = "parameter 'p'";
    s.parameters = {"p", "n"};
    s.self_index = 0;
    s.function = function;
    s.pointee = pointee;
    return s;
}

std::vector<PointerSite> pointer_constraint_sites() {
    std::vector<PointerSite> out;
    for (const bool reference : {false, true}) {
        for (const bool constant : {false, true}) {
            for (const bool input : {false, true}) {
                for (const bool nested : {false, true}) {
                    for (const bool top : {false, true}) {
                        for (const bool object : {false, true}) {
                            PointerSite s =
                                pointer_site(FunctionClass::Method,
                                     PointeeClass::Scalar);
                            s.reference = reference;
                            s.pointee_const = constant;
                            s.input = input;
                            s.nested = nested;
                            s.top_level_parameter = top;
                            s.has_object = object;
                            out.push_back(s);
                        }
                    }
                }
            }
        }
    }

    return out;
}

std::vector<PointerSite> pointer_convention_sites() {
    std::vector<PointerSite> out;
    for (const FunctionClass function :
         {FunctionClass::Free, FunctionClass::Method, FunctionClass::Ctor}) {
        for (const PointeeClass pointee :
             {PointeeClass::Scalar, PointeeClass::Collection}) {
            for (int bits = 0; bits < 1 << 9; bits++) {
                PointerSite s = pointer_site(function, pointee);
                s.reference = bits & 1;
                s.pointee_const = bits & 2;
                s.input = bits & 4;
                s.nested = bits & 8;
                s.has_object = bits & 16;
                s.next_is_integer = bits & 32;
                s.evidence.stored_into_member = bits & 64;
                s.evidence.escapes = bits & 128;
                s.evidence.only_read = bits & 256;
                s.evidence.body_visible = s.evidence.only_read;
                s.top_level_parameter = !s.nested;
                out.push_back(s);
            }
        }
    }

    return out;
}

template <class S, class Resolve>
void check_agreement(const char *client, const std::vector<S> &sites, Resolve resolve,
             const std::vector<const char *> &known = {}) {
    int contradictions = 0;
    std::string first;
    for (const S &site : sites) {
        const auto resolved = resolve(site);
        if (resolved || mentions(resolved.error(), "missing") ||
            std::ranges::any_of(known, [&](const char *phrase) {
                return mentions(resolved.error(), phrase);
            })) {
            continue;
        }

        if (contradictions++ == 0) {
            first = resolved.error();
        }
    }

    check(contradictions == 0, std::string(client) +
                       ": the conventions contradict a constraint at " +
                       std::to_string(contradictions) + " sites, e.g. " + first);
}

} // namespace

void contract_property_checks() {
    const auto direction_sites_all = direction_sites();
    const auto consume_sites_all = consume_sites();
    const auto ownership_sites_all = ownership_sites();
    const auto pointer_sites_all = pointer_constraint_sites();

    {
        Tally t;
        tally(direction_schema(), direction_sites_all, direction_engine_site,
              fact_assignments(direction_schema()), t);
        check_names_and_liveness("direction", direction_schema(), t);
    }

    {
        Tally t;
        tally(consume_schema(), consume_sites_all, consume_engine_site,
              fact_assignments(consume_schema()), t);
        check_names_and_liveness("consume", consume_schema(), t);
    }

    {
        Tally t;
        tally(ownership_schema(), ownership_sites_all, ownership_engine_site,
              fact_assignments(ownership_schema(),
                       {"parent:param:a", "parent:param:b", "parent:param:zz"}),
              t);
        check_names_and_liveness("ownership", ownership_schema(), t);
    }

    {
        Tally t;
        tally(pointer_schema(), pointer_sites_all, pointer_engine_site,
              fact_assignments(pointer_schema(), {"extent:3", "extent:param:n"}), t);
        check_names_and_liveness("pointer", pointer_schema(), t);
    }

    auto direction = DirectionResolver::make({}, {});
    auto consume = ConsumeResolver::make({}, {});
    auto ownership = OwnershipResolver::make({});
    auto pointer = PointerContractResolver::make({});
    check(direction && consume && ownership && pointer, "the conventions load");
    if (!(direction && consume && ownership && pointer)) {
        return;
    }

    // Known: the convention that a parameter assigned before it is read is an output cannot see
    // whether the parameter is a slot the call can fill (`param.output_slot` is not a rule
    // field), so for a reference to a view or retained type it picks `out` and the constraint
    // refuses it.
    check_agreement("direction", direction_sites_all,
            [&](const DirectionSite &s) { return direction->resolve(s, {}); },
            {"direction:out needs a single non-const reference"});
    check_agreement("consume", consume_sites_all,
            [&](const ConsumeSite &s) { return consume->resolve(s, {}); });
    check_agreement("ownership", ownership_sites_all,
            [&](const OwnershipSite &s) { return ownership->resolve(s, {}); });
    // Known: `nonconst-pointee-writable` also applies to pointers in provider storage, which
    // the constraint then refuses until the user states `writable:false`; and a writable input
    // whose lifetime no convention settles is refused as outliving the call, not reported as
    // missing.
    check_agreement("pointer", pointer_convention_sites(),
            [&](const PointerSite &s) { return pointer->resolve_pointer(s, {}); },
            {"needs write-through", "cannot outlive the call"});
}
