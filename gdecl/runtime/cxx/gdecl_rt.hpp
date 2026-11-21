#ifndef GDECL_RT_HPP
#define GDECL_RT_HPP

#include <cbor.h>

#include <algorithm>
#include <array>
#include <atomic>
#include <bit>
#include <compare>
#include <concepts>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <expected>
#include <functional>
#include <memory>
#include <optional>
#include <ranges>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <type_traits>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

namespace gdecl {

[[noreturn]] inline void
contract_violation(const char *what)
{
    fprintf(stderr, "gdecl: contract violation: %s\n", what);
    abort();
}

struct Problem {
    enum class Kind {
        UndefinedNode, // declared but never defined
        Cycle,	       // an `acyclic` field leads back to its own node
        ForeignRef,    // a Ref from another builder, or one that was never declared
        OutOfMemory
    };
    Kind kind;
    std::string node_type;	     // UndefinedNode, Cycle
    uint32_t id = 0;	     // the builder's id of the node
    std::string field;	     // Cycle
    std::vector<uint32_t> cycle; // Cycle: the builder ids of every node in the cycle (this one included), ascending
};

inline Problem
problem(Problem::Kind kind, std::string node_type = {}, uint32_t id = 0, std::string field = {},
    std::vector<uint32_t> cycle = {})
{
    return Problem { kind, std::move(node_type), id, std::move(field), std::move(cycle) };
}

using Problems = std::vector<Problem>;
template <class T> using Result = std::expected<T, Problems>;

inline std::string
to_string(const Problem &p)
{
    switch (p.kind) {
    case Problem::Kind::UndefinedNode:
        return p.node_type + "#" + std::to_string(p.id) + ": declared but never defined";
    case Problem::Kind::Cycle: {
        std::string msg = p.node_type + "#" + std::to_string(p.id) + ": cycle through field " + p.field;
        std::string others;
        for (uint32_t other : p.cycle) {
            if (other != p.id) {
                others += (others.empty() ? "" : ", ") + p.node_type + "#" + std::to_string(other);
            }
        }

        return others.empty() ? msg : msg + " (together with " + others + ")";
    }
    case Problem::Kind::ForeignRef:
        return "reference to a node from another builder, or one that was never declared";
    case Problem::Kind::OutOfMemory:
        return "out of memory while encoding";
    }

    return {};
}

struct Bytes {
    std::string data;
    std::strong_ordering operator<=>(const Bytes &) const = default;
    bool operator==(const Bytes &) const = default;
};

struct Null {
    bool operator==(const Null &) const = default;
};

struct Value;
using Array = std::vector<Value>;

struct Value {
    std::variant<Null, int64_t, double, bool, std::string, Bytes, Array> v;
};

inline bool
operator==(const Value &a, const Value &b)
{
    if (a.v.index() != b.v.index()) {
        return false;
    }

    return std::visit(
        [&](const auto &x) -> bool {
            using T = std::decay_t<decltype(x)>;
            const T &y = std::get<T>(b.v);
            if constexpr (std::is_same_v<T, double>) {
                return std::bit_cast<uint64_t>(x) == std::bit_cast<uint64_t>(y);
            } else if constexpr (std::is_same_v<T, Array>) {
                return std::equal(x.begin(), x.end(), y.begin(), y.end());
            } else {
                return x == y;
            }
        },
        a.v);
}

class BuilderBase;
class Decoder;
class GraphBase;

namespace detail {

// Builders and graphs draw from one counter, so a ref never belongs to two of them.
inline uint32_t
next_owner()
{
    static std::atomic<uint32_t> n { 1 };
    return n++;
}

} // namespace detail

template <class T> class Ref {
    uint32_t owner_; // first, so refs order by builder and then by id
    uint32_t id_;
    Ref(uint32_t id, uint32_t owner)
        : owner_(owner)
        , id_(id)
    {
    }

    friend class BuilderBase;
    friend class Decoder;
    friend class GraphBase;

    public:
    Ref() = delete;
    uint32_t id() const { return id_; }
    uint32_t owner() const { return owner_; }
    std::strong_ordering operator<=>(const Ref &) const = default;
};

template <class T> class Ticket {
    Ref<T> ref_;
    bool live_ = true;
    explicit Ticket(Ref<T> r)
        : ref_(r)
    {
    }

    friend class BuilderBase;

    public:
    Ticket(const Ticket &) = delete;
    Ticket &operator=(const Ticket &) = delete;
    Ticket(Ticket &&o) noexcept
        : ref_(o.ref_)
        , live_(std::exchange(o.live_, false))
    {
    }

    Ticket &operator=(Ticket &&) = delete;
};

template <class T> struct Declared {
    Ref<T> ref;
    Ticket<T> ticket;
};

class BuilderBase {
    uint32_t owner_;

    protected:
    uint32_t next_ = 0;
    BuilderBase()
        : owner_(detail::next_owner())
    {
    }

    BuilderBase(const BuilderBase &) = delete;
    BuilderBase &operator=(const BuilderBase &) = delete;
    BuilderBase(BuilderBase &&) = default;
    BuilderBase &operator=(BuilderBase &&) = default;
    uint32_t owner() const { return owner_; }

    template <class T> Declared<T> make(uint32_t id)
    {
        Ref<T> r { id, owner_ };
        return Declared<T> { r, Ticket<T> { r } };
    }

    template <class T> uint32_t take(Ticket<T> &&t) const
    {
        if (!t.live_) {
            contract_violation("define: this node was already defined (or its ticket was moved from)");
        }

        if (t.ref_.owner() != owner_) {
            contract_violation("define: the ticket belongs to another builder");
        }

        t.live_ = false;
        return t.ref_.id();
    }
};

template <class T> class Box {
    std::unique_ptr<T> p_;

    T &checked() const
    {
        if (!p_) {
            contract_violation("Box: use of a moved-from Box");
        }

        return *p_;
    }

    public:
    Box()
        : p_(std::make_unique<T>())
    {
    }

    Box(T v)
        : p_(std::make_unique<T>(std::move(v)))
    {
    }

    Box(const Box &o)
        : p_(o.p_ ? std::make_unique<T>(*o.p_) : nullptr)
    {
    }

    Box(Box &&) noexcept = default;
    Box &operator=(const Box &o)
    {
        if (this != &o) {
            p_ = o.p_ ? std::make_unique<T>(*o.p_) : nullptr;
        }

        return *this;
    }

    Box &operator=(Box &&) noexcept = default;
    T &operator*() { return checked(); }
    const T &operator*() const { return checked(); }
    T *operator->() { return &checked(); }
    const T *operator->() const { return &checked(); }
    bool operator==(const Box &o) const { return **this == *o; }
    // Always partial: a return type that depended on T's own ordering would be circular for recursive types.
    std::partial_ordering operator<=>(const Box &o) const { return **this <=> *o; }
};

struct Canon {
    uint32_t owner = 0;
    std::vector<int64_t> index; // builder id -> position in the document
    mutable Problems problems;
};

// Every overload is declared before any is defined, so a container of containers finds the right one however they
// nest. (A call inside these templates would also find them through ADL on the Canon argument, which lives here.)
template <class T> [[nodiscard]] Value to_value(const Canon &c, const Ref<T> &r);
template <class T> [[nodiscard]] Value to_value(const Canon &c, const Box<T> &b);
template <class T> [[nodiscard]] Value to_value(const Canon &c, const std::vector<T> &xs);
template <class T> [[nodiscard]] Value to_value(const Canon &c, const std::optional<T> &x);
template <class... Ts> [[nodiscard]] Value to_value(const Canon &c, const std::tuple<Ts...> &t);

[[nodiscard]] inline Value
to_value(const Canon &, int64_t x)
{
    return { x };
}
[[nodiscard]] inline Value
to_value(const Canon &, double x)
{
    return { x };
}
[[nodiscard]] inline Value
to_value(const Canon &, bool x)
{
    return { x };
}
[[nodiscard]] inline Value
to_value(const Canon &, const std::string &x)
{
    return { x };
}
[[nodiscard]] inline Value
to_value(const Canon &, const Bytes &x)
{
    return { x };
}

template <std::integral T>
    requires(!std::same_as<T, bool> && !std::same_as<T, int64_t> && (std::is_signed_v<T> || sizeof(T) < 8))
[[nodiscard]] Value
to_value(const Canon &, T x)
{
    return { static_cast<int64_t>(x) };
}

template <class T>
Value
to_value(const Canon &c, const Ref<T> &r)
{
    if (r.owner() != c.owner || r.id() >= c.index.size() || c.index[r.id()] < 0) {
        c.problems.push_back(problem(Problem::Kind::ForeignRef));
        return { int64_t(-1) };
    }

    return { c.index[r.id()] };
}

template <class T>
Value
to_value(const Canon &c, const Box<T> &b)
{
    return to_value(c, *b);
}

template <class T>
Value
to_value(const Canon &c, const std::vector<T> &xs)
{
    Array out;
    out.reserve(xs.size());
    for (const T &x : xs) {
        out.push_back(to_value(c, x));
    }

    return { std::move(out) };
}

template <class T>
Value
to_value(const Canon &c, const std::optional<T> &x)
{
    if (!x) {
        return { Null {} };
    }

    return { Array { to_value(c, *x) } };
}

template <class... Ts>
Value
to_value(const Canon &c, const std::tuple<Ts...> &t)
{
    return { std::apply([&](const Ts &...xs) { return Array { to_value(c, xs)... }; }, t) };
}

// Whether `to_value` can encode a T, looking inside containers (the overloads for vector, optional, tuple and Box
// accept any element type, so a plain `requires { to_value(c, x) }` would say yes for a vector of anything). Meant to
// be evaluated once, after every overload is declared, as the generated headers do in their closing static_asserts: a
// trait (or concept) is cached at its first evaluation, so asking earlier can lock in a wrong answer.
template <class T> struct is_serializable : std::bool_constant < requires(const Canon &c, const T &x) {
    {
        to_value(c, x)
    } -> std::same_as<Value>;
}> {};
template <class T> struct is_serializable<Ref<T>> : std::true_type { };
template <class T> struct is_serializable<Box<T>> : is_serializable<T> { };
template <class T> struct is_serializable<std::vector<T>> : is_serializable<T> { };
template <class T> struct is_serializable<std::optional<T>> : is_serializable<T> { };
template <class... Ts>
struct is_serializable<std::tuple<Ts...>> : std::bool_constant<(is_serializable<Ts>::value && ...)> { };

namespace detail {

struct Item {
    cbor_item_t *p;
    explicit Item(cbor_item_t *item)
        : p(item)
    {
    }

    Item(const Item &) = delete;
    Item &operator=(const Item &) = delete;
    ~Item()
    {
        if (p != nullptr) {
            cbor_decref(&p);
        }
    }

    cbor_item_t *release()
    {
        cbor_item_t *r = p;
        p = nullptr;
        return r;
    }
};

inline cbor_item_t *build(const Value &v);

inline cbor_item_t *
build_int(int64_t x)
{
    if (x >= 0) {
        return cbor_build_uint64(static_cast<uint64_t>(x));
    }

    return cbor_build_negint64(~static_cast<uint64_t>(x)); // -1 - x
}

inline cbor_item_t *
build_array(const Array &a)
{
    Item arr(cbor_new_definite_array(a.size()));
    if (arr.p == nullptr) {
        return nullptr;
    }

    for (const Value &e : a) {
        Item child(build(e));
        if (child.p == nullptr || !cbor_array_push(arr.p, child.p)) { // push takes its own reference
            return nullptr;
        }
    }

    return arr.release();
}

inline cbor_item_t *
build(const Value &v)
{
    return std::visit(
        [](const auto &x) -> cbor_item_t * {
            using T = std::decay_t<decltype(x)>;
            if constexpr (std::is_same_v<T, Null>) {
                return cbor_build_ctrl(CBOR_CTRL_NULL);
            } else if constexpr (std::is_same_v<T, int64_t>) {
                return build_int(x);
            } else if constexpr (std::is_same_v<T, double>) {
                return cbor_build_float8(x);
            } else if constexpr (std::is_same_v<T, bool>) {
                return cbor_build_bool(x);
            } else if constexpr (std::is_same_v<T, std::string>) {
                return cbor_build_stringn(x.data(), x.size()); // copies
            } else if constexpr (std::is_same_v<T, Bytes>) {
                return cbor_build_bytestring(reinterpret_cast<const unsigned char *>(x.data.data()),
                x.data.size());
            } else if constexpr (std::is_same_v<T, Array>) {
                return build_array(x);
            } else {
                static_assert(sizeof(T) == 0, "unhandled Value alternative");
            }
        },
        v.v);
}

} // namespace detail

inline Result<std::string>
to_cbor(const Value &v)
{
    detail::Item root(detail::build(v));
    if (root.p == nullptr) {
        return std::unexpected(Problems { problem(Problem::Kind::OutOfMemory) });
    }

    unsigned char *buf = nullptr;
    size_t size = 0;
    size_t len = cbor_serialize_alloc(root.p, &buf, &size);
    if (len == 0 || buf == nullptr) {
        return std::unexpected(Problems { problem(Problem::Kind::OutOfMemory) });
    }

    std::string out(reinterpret_cast<const char *>(buf), len);
    free(buf);
    return out;
}

namespace detail {

inline std::expected<Value, std::string>
parse(const cbor_item_t *item)
{
    switch (cbor_typeof(item)) {
    case CBOR_TYPE_UINT:
    case CBOR_TYPE_NEGINT: {
        const uint64_t raw = cbor_get_int(item);
        if (raw > static_cast<uint64_t>(INT64_MAX)) {
            return std::unexpected(std::string("integer out of range"));
        }

        const int64_t x = static_cast<int64_t>(raw);
        return Value { cbor_typeof(item) == CBOR_TYPE_UINT ? x : -1 - x };
    }
    case CBOR_TYPE_BYTESTRING:
        if (!cbor_bytestring_is_definite(item)) {
            return std::unexpected(std::string("indefinite byte string"));
        }

        return Value { Bytes { std::string(reinterpret_cast<const char *>(cbor_bytestring_handle(item)),
            cbor_bytestring_length(item)) } };
    case CBOR_TYPE_STRING:
        if (!cbor_string_is_definite(item)) {
            return std::unexpected(std::string("indefinite string"));
        }

        return Value { std::string(reinterpret_cast<const char *>(cbor_string_handle(item)),
            cbor_string_length(item)) };
    case CBOR_TYPE_ARRAY: {
        if (!cbor_array_is_definite(item)) {
            return std::unexpected(std::string("indefinite array"));
        }

        Array out;
        cbor_item_t **handle = cbor_array_handle(item);
        for (size_t i = 0; i < cbor_array_size(item); i++) {
            auto child = parse(handle[i]);
            if (!child) {
                return child;
            }

            out.push_back(std::move(*child));
        }

        return Value { std::move(out) };
    }
    case CBOR_TYPE_FLOAT_CTRL:
        if (cbor_is_null(item)) {
            return Value { Null {} };
        }

        if (cbor_is_bool(item)) {
            return Value { cbor_get_bool(item) };
        }

        if (cbor_is_float(item)) {
            return Value { cbor_float_get_float(item) };
        }

        return std::unexpected(std::string("unsupported simple value"));
    default:
        return std::unexpected(std::string("unsupported CBOR item (map or tag)"));
    }
}

} // namespace detail

inline std::expected<Value, std::string>
from_cbor(std::string_view bytes)
{
    cbor_load_result result;
    detail::Item root(cbor_load(reinterpret_cast<const unsigned char *>(bytes.data()), bytes.size(), &result));
    if (root.p == nullptr || result.error.code != CBOR_ERR_NONE) {
        return std::unexpected(std::string("malformed CBOR"));
    }

    if (result.read != bytes.size()) {
        return std::unexpected(std::string("trailing bytes after the CBOR document"));
    }

    return detail::parse(root.p);
}

template <class T> struct As { };

using ReadErrors = std::vector<std::string>;
template <class T> using Read = std::expected<T, ReadErrors>;

[[nodiscard]] inline std::string
describe(const Value &v)
{
    return std::visit(
        [](const auto &x) -> std::string {
            using T = std::decay_t<decltype(x)>;
            if constexpr (std::is_same_v<T, Null>) {
                return "null";
            } else if constexpr (std::is_same_v<T, int64_t>) {
                return "int";
            } else if constexpr (std::is_same_v<T, double>) {
                return "float";
            } else if constexpr (std::is_same_v<T, bool>) {
                return "bool";
            } else if constexpr (std::is_same_v<T, std::string>) {
                return "string";
            } else if constexpr (std::is_same_v<T, Bytes>) {
                return "bytes";
            } else {
                return "list of " + std::to_string(x.size());
            }
        },
        v.v);
}

struct Variant {
    int64_t tag;
    std::span<const Value> fields;
};

class Decoder {
    std::span<const std::string_view> names_;
    std::vector<int64_t> tags_;
    uint32_t owner_ = detail::next_owner();
    std::string path_;
    bool node_failed_ = false;
    ReadErrors errors_;

    public:
    class [[nodiscard]] Scope {
        Decoder &d_;
        std::string saved_;

        public:
        Scope(Decoder &d, std::string whole)
            : d_(d)
            , saved_(std::exchange(d.path_, std::move(whole)))
        {
        }

        Scope(const Scope &) = delete;
        Scope &operator=(const Scope &) = delete;
        ~Scope() { d_.path_ = std::move(saved_); }
    };

    Decoder(std::span<const std::string_view> names, std::vector<int64_t> tags)
        : names_(names)
        , tags_(std::move(tags))
    {
    }

    uint32_t owner() const { return owner_; }
    size_t node_count() const { return tags_.size(); }
    int64_t tag_of(size_t index) const { return tags_[index]; }
    ReadErrors take_errors() { return std::move(errors_); }

    Scope at(std::string whole)
    {
        node_failed_ = false;
        return Scope(*this, std::move(whole));
    }

    Scope field(std::string_view name) { return Scope(*this, path_ + '.' + std::string(name)); }
    Scope index(size_t i) { return Scope(*this, path_ + '[' + std::to_string(i) + ']'); }

    template <class T> std::optional<T> fail(const std::string &message)
    {
        if (!node_failed_) {
            node_failed_ = true;
            errors_.push_back(path_ + ": " + message);
        }

        return std::nullopt;
    }

    template <class T> std::optional<T> expected(std::string_view what, const Value &found)
    {
        return fail<T>("expected " + std::string(what) + ", found " + describe(found));
    }

    std::optional<std::span<const Value>> items(std::string_view what, size_t n, const Value &v)
    {
        const Array *a = std::get_if<Array>(&v.v);
        if (a == nullptr || a->size() != n) {
            return expected<std::span<const Value>>(what, v);
        }

        return std::span<const Value>(*a);
    }

    std::optional<Variant> variant(std::string_view name, size_t count, const Value &v)
    {
        const Array *a = std::get_if<Array>(&v.v);
        const int64_t *tag = (a != nullptr && !a->empty()) ? std::get_if<int64_t>(&(*a)[0].v) : nullptr;
        if (tag == nullptr) {
            return expected<Variant>("a variant of " + std::string(name) + " (a list starting with a tag)",
                v);
        }

        if (*tag < 0 || static_cast<uint64_t>(*tag) >= count) {
            return fail<Variant>("tag " + std::to_string(*tag) + " out of range for " + std::string(name) +
                " (" + std::to_string(count) + " constructors)");
        }

        return Variant { *tag, std::span<const Value>(*a).subspan(1) };
    }

    bool arity(std::string_view ctor, size_t expected_fields, const Variant &v)
    {
        if (v.fields.size() == expected_fields) {
            return true;
        }

        (void)fail<int>(std::string(ctor) + " expects " + std::to_string(expected_fields) + " fields, found " +
            std::to_string(v.fields.size()));
        return false;
    }

    std::optional<std::span<const Value>> node_fields(size_t n, const Value &v)
    {
        const Array *a = std::get_if<Array>(&v.v);
        if (a == nullptr || a->empty()) {
            return expected<std::span<const Value>>("a node", v);
        }

        if (a->size() - 1 != n) {
            return fail<std::span<const Value>>(
                "expected " + std::to_string(n) + " fields, found " + std::to_string(a->size() - 1));
        }

        return std::span<const Value>(*a).subspan(1);
    }

    template <class T> std::optional<Ref<T>> ref(int64_t expected_tag, const Value &v)
    {
        const int64_t *r = std::get_if<int64_t>(&v.v);
        if (r == nullptr) {
            return expected<Ref<T>>("Ref " + std::string(names_[expected_tag]), v);
        }

        if (*r < 0 || static_cast<uint64_t>(*r) >= tags_.size()) {
            return fail<Ref<T>>(
                "ref " + std::to_string(*r) + " out of range (" + std::to_string(tags_.size()) + " nodes)");
        }

        if (tags_[*r] != expected_tag) {
            return fail<Ref<T>>("ref " + std::to_string(*r) + " is a " + std::string(names_[tags_[*r]]) +
                ", expected a " + std::string(names_[expected_tag]));
        }

        return Ref<T>(static_cast<uint32_t>(*r), owner_);
    }
};

struct Document {
    std::span<const Value> nodes;
    const Value *root;
    std::vector<int64_t> tags;
};

[[nodiscard]] inline Read<Document>
read_document(const Value &doc, std::string_view schema, std::span<const std::string_view> node_names)
{
    const Array *top = std::get_if<Array>(&doc.v);
    const std::string *name = (top != nullptr && top->size() == 3) ? std::get_if<std::string>(&(*top)[0].v) :
                                     nullptr;
    const Array *nodes = (name != nullptr) ? std::get_if<Array>(&(*top)[2].v) : nullptr;
    if (nodes == nullptr) {
        return std::unexpected(ReadErrors { "document: expected (schema root nodes)" });
    }

    if (*name != schema) {
        return std::unexpected(
            ReadErrors { "document: schema is \"" + *name + "\", expected \"" + std::string(schema) + "\"" });
    }

    Document out { std::span<const Value>(*nodes), &(*top)[1], {} };
    for (size_t i = 0; i < nodes->size(); i++) {
        const Array *node = std::get_if<Array>(&(*nodes)[i].v);
        const int64_t *tag = (node != nullptr && !node->empty()) ? std::get_if<int64_t>(&(*node)[0].v) :
                                       nullptr;
        if (tag == nullptr) {
            return std::unexpected(ReadErrors { "node[" + std::to_string(i) +
                "]: expected a list starting with a type tag, found " + describe((*nodes)[i]) });
        }

        if (*tag < 0 || static_cast<uint64_t>(*tag) >= node_names.size()) {
            return std::unexpected(
                ReadErrors { "node[" + std::to_string(i) + "]: type tag " + std::to_string(*tag) +
                " out of range (" + std::to_string(node_names.size()) + " node types)" });
        }

        out.tags.push_back(*tag);
    }

    return out;
}

[[nodiscard]] std::optional<int64_t> from_value(Decoder &, const Value &, As<int64_t>);
[[nodiscard]] std::optional<double> from_value(Decoder &, const Value &, As<double>);
[[nodiscard]] std::optional<bool> from_value(Decoder &, const Value &, As<bool>);
[[nodiscard]] std::optional<std::string> from_value(Decoder &, const Value &, As<std::string>);
[[nodiscard]] std::optional<Bytes> from_value(Decoder &, const Value &, As<Bytes>);
template <class T> [[nodiscard]] std::optional<Ref<T>> from_value(Decoder &, const Value &, As<Ref<T>>);
template <class T> [[nodiscard]] std::optional<Box<T>> from_value(Decoder &, const Value &, As<Box<T>>);
template <class T> [[nodiscard]] std::optional<std::vector<T>> from_value(Decoder &, const Value &, As<std::vector<T>>);
template <class T>
[[nodiscard]] std::optional<std::optional<T>> from_value(Decoder &, const Value &, As<std::optional<T>>);
template <class... Ts>
[[nodiscard]] std::optional<std::tuple<Ts...>> from_value(Decoder &, const Value &, As<std::tuple<Ts...>>);

[[nodiscard]] inline std::optional<int64_t>
from_value(Decoder &d, const Value &v, As<int64_t>)
{
    if (const int64_t *x = std::get_if<int64_t>(&v.v)) {
        return *x;
    }

    return d.expected<int64_t>("Int", v);
}

[[nodiscard]] inline std::optional<double>
from_value(Decoder &d, const Value &v, As<double>)
{
    if (const double *x = std::get_if<double>(&v.v)) {
        return *x;
    }

    return d.expected<double>("Float", v);
}

[[nodiscard]] inline std::optional<bool>
from_value(Decoder &d, const Value &v, As<bool>)
{
    if (const bool *x = std::get_if<bool>(&v.v)) {
        return *x;
    }

    return d.expected<bool>("Bool", v);
}

[[nodiscard]] inline std::optional<std::string>
from_value(Decoder &d, const Value &v, As<std::string>)
{
    if (const std::string *x = std::get_if<std::string>(&v.v)) {
        return *x;
    }

    return d.expected<std::string>("String", v);
}

[[nodiscard]] inline std::optional<Bytes>
from_value(Decoder &d, const Value &v, As<Bytes>)
{
    if (const Bytes *x = std::get_if<Bytes>(&v.v)) {
        return *x;
    }

    return d.expected<Bytes>("Bytes", v);
}

template <class T>
std::optional<Ref<T>>
from_value(Decoder &d, const Value &v, As<Ref<T>>)
{
    return d.ref<T>(node_tag(As<T> {}), v);
}

template <class T>
std::optional<Box<T>>
from_value(Decoder &d, const Value &v, As<Box<T>>)
{
    return from_value(d, v, As<T> {}).transform([](T x) { return Box<T>(std::move(x)); });
}

template <class T>
std::optional<std::vector<T>>
from_value(Decoder &d, const Value &v, As<std::vector<T>>)
{
    const Array *a = std::get_if<Array>(&v.v);
    if (a == nullptr) {
        return d.expected<std::vector<T>>("List", v);
    }

    std::vector<T> out;
    out.reserve(a->size());
    for (size_t i = 0; i < a->size(); i++) {
        auto at = d.index(i);
        auto x = from_value(d, (*a)[i], As<T> {});
        if (!x) {
            return std::nullopt;
        }

        out.push_back(std::move(*x));
    }

    return out;
}

template <class T>
std::optional<std::optional<T>>
from_value(Decoder &d, const Value &v, As<std::optional<T>>)
{
    if (std::holds_alternative<Null>(v.v)) {
        return std::optional<T> {};
    }

    const Array *a = std::get_if<Array>(&v.v);
    if (a == nullptr || a->size() != 1) {
        return d.expected<std::optional<T>>("Option (null or a one-element list)", v);
    }

    auto at = d.field("some");
    auto x = from_value(d, (*a)[0], As<T> {});
    if (!x) {
        return std::nullopt;
    }

    return std::optional<T> { std::move(*x) };
}

namespace detail {

template <class... Ts, size_t... Is>
std::optional<std::tuple<Ts...>>
read_tuple(Decoder &d, std::span<const Value> items, std::index_sequence<Is...>)
{
    std::tuple<std::optional<Ts>...> parts { [&] {
        auto at = d.index(Is);
        return from_value(d, items[Is], As<Ts> {});
    }()... };
    if (!(std::get<Is>(parts).has_value() && ...)) {
        return std::nullopt;
    }

    return std::tuple<Ts...> { std::move(*std::get<Is>(parts))... };
}

} // namespace detail

template <class... Ts>
std::optional<std::tuple<Ts...>>
from_value(Decoder &d, const Value &v, As<std::tuple<Ts...>>)
{
    const auto items = d.items("tuple of " + std::to_string(sizeof...(Ts)), sizeof...(Ts), v);
    if (!items) {
        return std::nullopt;
    }

    return detail::read_tuple<Ts...>(d, *items, std::index_sequence_for<Ts...> {});
}

class GraphBase {
    uint32_t owner_;

    protected:
    explicit GraphBase(uint32_t owner)
        : owner_(owner)
    {
    }

    template <class T> Ref<T> make_ref(uint32_t id) const { return Ref<T>(id, owner_); }
    uint32_t checked(uint32_t ref_owner, uint32_t id) const
    {
        if (ref_owner != owner_) {
            contract_violation("a Ref from another graph or builder was used to look up a node");
        }

        return id;
    }
};

template <class Body> struct Table {
    std::vector<uint32_t> ids; // creation order
    std::vector<std::optional<Body>> bodies;
    std::unordered_map<uint32_t, size_t> slot;

    void declare(uint32_t id)
    {
        slot.emplace(id, ids.size());
        ids.push_back(id);
        bodies.emplace_back();
    }

    void define(uint32_t id, Body body)
    {
        auto it = slot.find(id);
        if (it == slot.end() || bodies[it->second]) {
            contract_violation("define: the node is not declared in this table, or already defined");
        }

        bodies[it->second] = std::move(body);
    }

    const Body &get(uint32_t id) const
    {
        auto it = slot.find(id);
        if (it == slot.end() || !bodies[it->second]) {
            contract_violation("get: the node is not in this graph");
        }

        return *bodies[it->second];
    }

    void note_undefined(std::string_view type_name, Problems &errs) const
    {
        for (size_t i = 0; i < ids.size(); i++) {
            if (!bodies[i]) {
                errs.push_back(problem(Problem::Kind::UndefinedNode, std::string(type_name), ids[i]));
            }
        }
    }

    void number(Canon &c, int64_t &next) const
    {
        for (uint32_t id : ids) {
            c.index[id] = next++;
        }
    }

    void append_nodes(const Canon &c, Array &out) const
    {
        for (const auto &body : bodies) {
            out.push_back(to_value(c, *body));
        }
    }
};

template <class T>
std::vector<uint32_t>
ref_ids(const Ref<T> &r)
{
    return { r.id() };
}
template <class T>
std::vector<uint32_t>
ref_ids(const std::optional<Ref<T>> &r)
{
    return r ? std::vector<uint32_t> { r->id() } : std::vector<uint32_t> {};
}
template <class R>
    requires std::ranges::input_range<R>
std::vector<uint32_t>
ref_ids(const R &rs)
{
    std::vector<uint32_t> out;
    for (const auto &r : rs) {
        out.push_back(r.id());
    }

    return out;
}

template <class Body, class Next>
    requires std::invocable<Next, const Body &>
std::vector<std::vector<uint32_t>>
cycles(const Table<Body> &t, Next next)
{
    const size_t n = t.ids.size();
    std::vector<std::vector<uint32_t>> succ(n);
    std::vector<bool> self_loop(n, false);
    for (size_t i = 0; i < n; i++) {
        for (uint32_t id : next(*t.bodies[i])) {
            auto it = t.slot.find(id);
            if (it != t.slot.end()) {
                succ[i].push_back(static_cast<uint32_t>(it->second));
                self_loop[i] = self_loop[i] || it->second == i;
            }
        }
    }

    constexpr uint32_t unvisited = UINT32_MAX;
    std::vector<uint32_t> index(n, unvisited), low(n, 0), stack;
    std::vector<bool> on_stack(n, false);
    struct Frame {
        uint32_t v;
        size_t edge;
    };
    std::vector<Frame> calls;
    std::vector<std::vector<uint32_t>> out;
    uint32_t counter = 0;
    auto enter = [&](uint32_t v) {
        index[v] = low[v] = counter++;
        stack.push_back(v);
        on_stack[v] = true;
        calls.push_back({ v, 0 });
    };
    for (uint32_t root = 0; root < n; root++) {
        if (index[root] != unvisited) {
            continue;
        }

        enter(root);
        while (!calls.empty()) {
            uint32_t v = calls.back().v;
            if (calls.back().edge < succ[v].size()) {
                uint32_t w = succ[v][calls.back().edge++];
                if (index[w] == unvisited) {
                    enter(w);
                } else if (on_stack[w]) {
                    low[v] = std::min(low[v], index[w]);
                }

                continue;
            }

            if (low[v] == index[v]) {
                std::vector<uint32_t> scc;
                uint32_t w;
                do {
                    w = stack.back();
                    stack.pop_back();
                    on_stack[w] = false;
                    scc.push_back(t.ids[w]);
                } while (w != v);
                if (scc.size() > 1 || self_loop[v]) {
                    std::sort(scc.begin(), scc.end());
                    out.push_back(std::move(scc));
                }
            }

            calls.pop_back();
            if (!calls.empty()) {
                uint32_t u = calls.back().v;
                low[u] = std::min(low[u], low[v]);
            }
        }
    }

    std::sort(out.begin(), out.end());
    return out;
}

} // namespace gdecl

template <class T> struct std::hash<gdecl::Ref<T>> {
    size_t operator()(const gdecl::Ref<T> &r) const noexcept
    {
        return std::hash<uint64_t> {}((uint64_t(r.owner()) << 32) | r.id());
    }
};

#endif
