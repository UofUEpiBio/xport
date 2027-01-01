// TODO(liv): this isn't technically runtime stuff esp. considering it is used by client code. Soln?

#ifndef XPORT_ANNOTATIONS_H
#define XPORT_ANNOTATIONS_H

#if defined(XPORT_PARSING) && XPORT_PARSING && defined(__clang__)
#define XPORT_ANNO(annotation) [[clang::annotate(annotation)]]
#else
#define XPORT_ANNO(annotation)
#endif

#ifdef __cplusplus
#include <array>
#include <cstddef>
#include <deque>
#include <functional>
#include <list>
#include <map>
#include <memory>
#include <optional>
#include <set>
#include <string>
#include <string_view>
#include <tuple>
#include <type_traits>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>
#if __cplusplus >= 202002L && __has_include(<span>)
#include <span>
#endif

namespace xport {

// What a type is at the boundary. An adapter declares one as `shape` and provides what that shape asks for.
namespace shapes {

inline constexpr std::size_t dynamic_extent = static_cast<std::size_t>(-1);

//   static std::string_view read(const Name &value);      // or anything a std::string_view can be made from
//   static Name build(std::string_view text);
struct text {};

// As text, but a Name refers to characters it does not own.
struct text_view {};

// Items in order, exactly Extent of them if that is fixed.
//
//   static std::size_t size(const Name &value);
//   template <class Sink> static void read(const Name &value, Sink &&sink);          // sink(item), in order
//   template <class Source> static Name build(std::size_t size, Source &&next);      // next() is the next item
//
// Items that are contiguous in memory may also provide, as templates:
//
//   static const T *data(const Name &value);      // allows bulk copies, views and handing the storage over
//   static Name copy(const T *first, std::size_t size);
//
// Only a contiguous sequence of no fixed extent can hold handles to classes; it must also have value_type,
// begin() and end().
template <class T, std::size_t Extent = dynamic_extent> struct sequence {};

// Items in memory that a Name refers to and does not own. T is const if the library only reads them.
//
//   static T *data(const Name &value);
//   static std::size_t size(const Name &value);
//   static Name over(T *first, std::size_t size);
template <class T, std::size_t Extent = dynamic_extent> struct view {};

// Distinct items: size, read and build, as for a sequence. build may drop repeated items; xport refuses the value
// if it does.
template <class T> struct set {};

// Entries with distinct keys: size, read and build, with sink(key, mapped) and next() giving a std::pair.
template <class K, class V> struct map {};

//   static bool has(const Name &value);
//   static const T &get(const Name &value);
//   static Name none();
//   static Name some(T item);
template <class T> struct optional {};

//   template <std::size_t I> static const auto &get(const Name &value);
//   static Name build(T... parts);
template <class A, class B> struct pair {};
template <class... T> struct tuple {};

//   static std::size_t index(const Name &value);
//   template <std::size_t I> static const auto &get(const Name &value);
//   template <std::size_t I, class T> static Name build(T item);      // the I-th alternative
template <class... T> struct variant {};

// Sole ownership of a T that delete frees.
//
//   static T *release(Name &pointer);      // gives up ownership
//   static Name adopt(T *object);
template <class T> struct unique {};

// Shared ownership. A Name is default-constructible as null, and copying it shares.
//
//   static T *get(const Name &pointer);
//   static Name share(std::shared_ptr<T> object);      // optional: shares ownership with object
//   static Name adopt(T *object);                      // optional: takes over an object from new that has no owner
//
// The library can always be passed back what it handed out. An object xport made needs share, or, while no other
// pointer has shared it, adopt, which suits intrusive counts.
template <class T> struct shared {};

// Watches an object that a shared pointer owns. A Name is default-constructible as watching nothing.
//
//   static Strong lock(const Name &pointer);      // Strong has an adapter of shape shared<T>
//   static Name watch(const Strong &pointer);
template <class T> struct weak {};

// A callable that owns what it calls. A Name is default-constructible as empty, and is called as a function.
// Signature may be const.
//
//   static bool empty(const Name &function);
//   template <class F> static Name build(F callable);
template <class Signature> struct function {};

// A callable that refers to one it does not own, and lasts as long as the call it is passed to. Only a parameter.
// A Name is default-constructible as empty.
//
//   template <class F> static Name over(F &callable);
template <class Signature> struct function_view {};

} // namespace shapes

// Specialize to carry a type across the boundary. Each standard type xport knows is one of these.
//
//   template <> struct xport::adapt<Name> {
//       using shape = xport::shapes::text;
//       static std::string read(const Name &value);
//       static Name build(std::string_view text);
//   };
template <class T, class Enable = void> struct adapt;

namespace detail {

// The boundary carries a container's items only, so its policies must be rebuildable from nothing.
template <class... Policy>
inline constexpr bool stateless = ((std::is_empty_v<Policy> && std::is_default_constructible_v<Policy>) && ...);

} // namespace detail

template <> struct adapt<std::string> {
	using shape = shapes::text;
	using spelling = std::string;

	static std::string_view read(const std::string &value) { return value; }
	static std::string build(std::string_view text) { return std::string(text); }
};

template <> struct adapt<std::string_view> {
	using shape = shapes::text_view;
	using spelling = std::string_view;

	static std::string_view read(std::string_view value) { return value; }
	static std::string_view build(std::string_view text) { return text; }
};

template <class T> struct adapt<std::optional<T>> {
	using shape = shapes::optional<T>;

	static bool has(const std::optional<T> &value) { return value.has_value(); }
	static const T &get(const std::optional<T> &value) { return *value; }
	static std::optional<T> none() { return std::nullopt; }
	static std::optional<T> some(T item) { return std::optional<T>(std::move(item)); }
};

template <class A, class B> struct adapt<std::pair<A, B>> {
	using shape = shapes::pair<A, B>;

	template <std::size_t I> static const auto &get(const std::pair<A, B> &value) { return std::get<I>(value); }
	static std::pair<A, B> build(A first, B second) { return {std::move(first), std::move(second)}; }
};

template <class... T> struct adapt<std::tuple<T...>> {
	using shape = shapes::tuple<T...>;

	template <std::size_t I> static const auto &get(const std::tuple<T...> &value) { return std::get<I>(value); }
	static std::tuple<T...> build(T... parts) { return std::tuple<T...>(std::move(parts)...); }
};

template <class... T> struct adapt<std::variant<T...>> {
	using shape = shapes::variant<T...>;

	static std::size_t index(const std::variant<T...> &value) { return value.index(); }
	template <std::size_t I> static const auto &get(const std::variant<T...> &value) { return std::get<I>(value); }
	template <std::size_t I, class U> static std::variant<T...> build(U item) {
		return std::variant<T...>(std::in_place_index<I>, std::move(item));
	}
};

template <class T> struct adapt<std::unique_ptr<T>, std::enable_if_t<!std::is_array_v<T>>> {
	using shape = shapes::unique<T>;

	static T *release(std::unique_ptr<T> &pointer) { return pointer.release(); }
	static std::unique_ptr<T> adopt(T *object) { return std::unique_ptr<T>(object); }
};

template <class T> struct adapt<std::shared_ptr<T>, std::enable_if_t<!std::is_array_v<T>>> {
	using shape = shapes::shared<T>;

	static T *get(const std::shared_ptr<T> &pointer) { return pointer.get(); }
	static std::shared_ptr<T> share(std::shared_ptr<T> object) { return object; }
};

template <class T> struct adapt<std::weak_ptr<T>, std::enable_if_t<!std::is_array_v<T>>> {
	using shape = shapes::weak<T>;

	static std::shared_ptr<T> lock(const std::weak_ptr<T> &pointer) { return pointer.lock(); }
	static std::weak_ptr<T> watch(const std::shared_ptr<T> &pointer) { return pointer; }
};

template <class Signature> struct adapt<std::function<Signature>> {
	using shape = shapes::function<Signature>;

	static bool empty(const std::function<Signature> &function) { return !function; }
	template <class F> static std::function<Signature> build(F callable) { return callable; }
};

template <class T, std::size_t N> struct adapt<std::array<T, N>> {
	using shape = shapes::sequence<T, N>;

	static std::size_t size(const std::array<T, N> &) { return N; }

	template <class Sink> static void read(const std::array<T, N> &value, Sink &&sink) {
		for (const auto &item : value) {
			sink(item);
		}
	}

	template <class Source> static std::array<T, N> build(std::size_t size, Source &&next) {
		std::array<T, N> out{};
		for (std::size_t i = 0; i < size; i++) {
			out[i] = next();
		}

		return out;
	}

	template <class V = std::array<T, N>> static auto data(const V &value) -> decltype(value.data()) {
		return value.data();
	}

	template <class V = std::array<T, N>> static V copy(const T *first, std::size_t size) {
		V out{};
		for (std::size_t i = 0; i < size; i++) {
			out[i] = first[i];
		}

		return out;
	}
};

#ifdef __cpp_lib_span
template <class T, std::size_t E> struct adapt<std::span<T, E>> {
	using shape = shapes::view<T, E>;

	static T *data(std::span<T, E> value) { return value.data(); }
	static std::size_t size(std::span<T, E> value) { return value.size(); }
	static std::span<T, E> over(T *first, std::size_t size) { return std::span<T, E>(first, size); }
};
#endif

template <class T, class A> struct adapt<std::vector<T, A>, std::enable_if_t<detail::stateless<A>>> {
	using shape = shapes::sequence<T>;

	static std::size_t size(const std::vector<T, A> &value) { return value.size(); }

	template <class Sink> static void read(const std::vector<T, A> &value, Sink &&sink) {
		for (const auto &item : value) {
			sink(item);
		}
	}

	template <class Source> static std::vector<T, A> build(std::size_t size, Source &&next) {
		std::vector<T, A> out;
		out.reserve(size);
		for (std::size_t i = 0; i < size; i++) {
			out.push_back(next());
		}

		return out;
	}

	// Templates, so that std::vector<bool>, which has no data(), still works.
	template <class V = std::vector<T, A>> static auto data(const V &value) -> decltype(value.data()) {
		return value.data();
	}

	template <class V = std::vector<T, A>> static V copy(const T *first, std::size_t size) {
		return V(first, first + size);
	}
};

template <class T, class A> struct adapt<std::deque<T, A>, std::enable_if_t<detail::stateless<A>>> {
	using shape = shapes::sequence<T>;

	static std::size_t size(const std::deque<T, A> &value) { return value.size(); }

	template <class Sink> static void read(const std::deque<T, A> &value, Sink &&sink) {
		for (const auto &item : value) {
			sink(item);
		}
	}

	template <class Source> static std::deque<T, A> build(std::size_t size, Source &&next) {
		std::deque<T, A> out;
		for (std::size_t i = 0; i < size; i++) {
			out.push_back(next());
		}

		return out;
	}
};

template <class T, class A> struct adapt<std::list<T, A>, std::enable_if_t<detail::stateless<A>>> {
	using shape = shapes::sequence<T>;

	static std::size_t size(const std::list<T, A> &value) { return value.size(); }

	template <class Sink> static void read(const std::list<T, A> &value, Sink &&sink) {
		for (const auto &item : value) {
			sink(item);
		}
	}

	template <class Source> static std::list<T, A> build(std::size_t size, Source &&next) {
		std::list<T, A> out;
		for (std::size_t i = 0; i < size; i++) {
			out.push_back(next());
		}

		return out;
	}
};

template <class T, class C, class A> struct adapt<std::set<T, C, A>, std::enable_if_t<detail::stateless<C, A>>> {
	using shape = shapes::set<T>;

	static std::size_t size(const std::set<T, C, A> &value) { return value.size(); }

	template <class Sink> static void read(const std::set<T, C, A> &value, Sink &&sink) {
		for (const auto &item : value) {
			sink(item);
		}
	}

	template <class Source> static std::set<T, C, A> build(std::size_t size, Source &&next) {
		std::set<T, C, A> out;
		for (std::size_t i = 0; i < size; i++) {
			out.insert(next());
		}

		return out;
	}
};

template <class K, class V, class C, class A>
struct adapt<std::map<K, V, C, A>, std::enable_if_t<detail::stateless<C, A>>> {
	using shape = shapes::map<K, V>;

	static std::size_t size(const std::map<K, V, C, A> &value) { return value.size(); }

	template <class Sink> static void read(const std::map<K, V, C, A> &value, Sink &&sink) {
		for (const auto &entry : value) {
			sink(entry.first, entry.second);
		}
	}

	template <class Source> static std::map<K, V, C, A> build(std::size_t size, Source &&next) {
		std::map<K, V, C, A> out;
		for (std::size_t i = 0; i < size; i++) {
			auto entry = next();
			out.emplace(std::move(entry.first), std::move(entry.second));
		}

		return out;
	}
};

template <class K, class V, class H, class E, class A>
struct adapt<std::unordered_map<K, V, H, E, A>, std::enable_if_t<detail::stateless<H, E, A>>> {
	using shape = shapes::map<K, V>;

	static std::size_t size(const std::unordered_map<K, V, H, E, A> &value) { return value.size(); }

	template <class Sink> static void read(const std::unordered_map<K, V, H, E, A> &value, Sink &&sink) {
		for (const auto &entry : value) {
			sink(entry.first, entry.second);
		}
	}

	template <class Source> static std::unordered_map<K, V, H, E, A> build(std::size_t size, Source &&next) {
		std::unordered_map<K, V, H, E, A> out;
		out.reserve(size);
		for (std::size_t i = 0; i < size; i++) {
			auto entry = next();
			out.emplace(std::move(entry.first), std::move(entry.second));
		}

		return out;
	}
};

} // namespace xport
#endif

#endif
