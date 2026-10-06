#ifndef XPORT_CONTRACT_HPP
#define XPORT_CONTRACT_HPP

#include <expected>
#include <optional>
#include <string>
#include <string_view>
#include <unordered_map>
#include <vector>

#include "api/model.hpp"
#include "api/signature.hpp"
#include "contracts/engine.hpp"
#include "contracts/typed.hpp"

namespace xport {

struct PointerFacts {
    std::optional<ExtentKind> extent;
    size_t count = 0;	  // extent: Count
    std::string extent_param; // extent: FromParam, by parameter name
    std::optional<bool> nullable, writable;
    std::optional<Lifetime> lifetime;
    std::optional<Aliasing> aliasing;
    std::optional<size_t> callback_parent; // argument that owns a raw callback result

    bool empty() const {
        return !extent && !nullable && !writable && !lifetime && !aliasing &&
               !callback_parent;
    }

    void overlay(const PointerFacts &stronger);
};

std::expected<PointerFacts, std::string> parse_pointer_facts(std::string_view text);

std::expected<std::vector<contracts::Entry>, std::string>
parse_pointer_entries(const std::vector<std::string> &entries);

enum class FunctionClass { Free, Static, Ctor, Method, Getter };
enum class PointeeClass { Scalar, String, Enum, Collection, Class };
enum class PointerForm { Pointer, Reference };
enum class Flow { In, Out };

namespace contracts {
template <> struct Vocabulary<FunctionClass> {
    static constexpr FunctionClass last = FunctionClass::Getter;
    static constexpr Named<FunctionClass> names[] = {
        {FunctionClass::Free, "free"},     {FunctionClass::Static, "static"},
        {FunctionClass::Ctor, "ctor"},     {FunctionClass::Method, "method"},
        {FunctionClass::Getter, "getter"},
    };
};
template <> struct Vocabulary<PointeeClass> {
    static constexpr PointeeClass last = PointeeClass::Class;
    static constexpr Named<PointeeClass> names[] = {
        {PointeeClass::Scalar, "scalar"}, {PointeeClass::String, "string"},
        {PointeeClass::Enum, "enum"},     {PointeeClass::Collection, "collection"},
        {PointeeClass::Class, "class"},
    };
};
template <> struct Vocabulary<PointerForm> {
    static constexpr PointerForm last = PointerForm::Reference;
    static constexpr Named<PointerForm> names[] = {{PointerForm::Pointer, "pointer"},
                               {PointerForm::Reference, "reference"}};
};
template <> struct Vocabulary<Flow> {
    static constexpr Flow last = Flow::Out;
    static constexpr Named<Flow> names[] = {{Flow::In, "in"}, {Flow::Out, "out"}};
};
} // namespace contracts

struct Evidence {
    bool body_visible = false;
    bool stored_into_member = false; // a member takes it
    bool stored_by_address = false;	 // a member refers or points to it
    bool escapes = false;		 // where it goes is unknown
    bool only_read = false; // every use is a dereference, subscript, comparison or null test
    bool nonnull = false;	// _Nonnull, or the nonnull attribute
    std::optional<Lifetime> captured; // capture_by: this or global
};

struct PointerSite : SignaturePosition {
    std::string path;		     // "elem", "arg0", "result", joined by '.'
    std::vector<std::string> parameters; // parameter names, for `extent:param:NAME`
    FunctionClass function = FunctionClass::Free;
    PointeeClass pointee = PointeeClass::Scalar;
    bool reference = false; // T&: one value, never null
    bool pointee_const = false;
    bool input = true;   // binding supplies the storage
    bool nested = false; // several pointers per value
    bool top_level_parameter = false;
    bool has_object = false;      // something can retain storage
    bool next_is_integer = false; // the following parameter has an integer type
    int self_index = -1;	      // the parameter this pointer is, for extent checks
    Evidence evidence;
};

const contracts::Schema &pointer_schema();
contracts::FactSet to_fact_set(const PointerFacts &facts);
PointerFacts to_pointer_facts(const contracts::FactSet &facts);
contracts::Site pointer_engine_site(const PointerSite &site);

Indirection lower_pointer(const PointerSite &site, const contracts::Resolution &resolution);

std::expected<Indirection, std::string> assemble_pointer(const PointerSite &site,
                             PointerFacts configured,
                             const PointerFacts &inline_facts);

} // namespace xport

#endif
