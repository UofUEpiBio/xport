#ifndef XPORT_CXX_HPP
#define XPORT_CXX_HPP

#include <algorithm>
#include <array>
#include <atomic>
#include <cstdlib>
#include <deque>
#include <exception>
#include <functional>
#include <initializer_list>
#include <map>
#include <memory>
#include <mutex>
#include <optional>
#include <string>
#include <string_view>
#include <tuple>
#include <type_traits>
#include <typeinfo>
#include <unordered_map>
#include <utility>
#include <vector>

#if defined(__has_include)
#if __has_include(<cxxabi.h>)
#include <cxxabi.h>
#define XPORT_HAVE_CXXABI 1
#endif
#endif

#include "xport.h"
#include "xport_abi.h"
#include "xport_checks.h"

#if defined(__cpp_rtti) || defined(__GXX_RTTI)
#define XPORT_HAVE_RTTI 1
#endif

namespace xport {

enum class NameSource {
	Hardcoded,
	PreferHardcoded,
	PreferRtti,
	Rtti,
};

struct Failure {
	xp_error_kind kind;
	std::string message;
	std::string subject = {};
};

namespace detail {

constexpr bool has_rtti =
#ifdef XPORT_HAVE_RTTI
    true;
#else
    false;
#endif

#ifdef XPORT_HAVE_RTTI
inline std::string demangle(const char *name) {
#ifdef XPORT_HAVE_CXXABI
	int status = 0;
	char *demangled = abi::__cxa_demangle(name, nullptr, nullptr, &status);
	if (status == 0 && demangled != nullptr) {
		std::string out = demangled;
		std::free(demangled);
		return out;
	}
#endif

	return name;
}

template <class T> std::string rtti_name(const T &e) {
	std::string name = demangle(typeid(e).name());
	for (std::string::size_type at; (at = name.find("::__1")) != std::string::npos;) {
		name.erase(at, 5);
	}

	return name;
}
#endif

template <NameSource Mode, class T> std::string specific_name(const T &e, const char *literal) {
	(void)e;
	if constexpr (Mode == NameSource::Hardcoded || Mode == NameSource::PreferHardcoded) {
		return literal;
	} else {
#ifdef XPORT_HAVE_RTTI
		return rtti_name(e) + " (via rtti)";
#else
		static_assert(Mode != NameSource::Rtti,
			      "exception_names = rtti needs an export shim compiled with RTTI");
		return literal;
#endif
	}
}

template <NameSource Mode> std::string generic_name(const std::exception &e) {
	(void)e;
	if constexpr (Mode == NameSource::Hardcoded) {
		return "std::exception";
	} else {
#ifdef XPORT_HAVE_RTTI
		std::string name = rtti_name(e);
		return Mode == NameSource::PreferHardcoded && name == "std::exception" ? name : name + " (via rtti)";
#else
		static_assert(Mode != NameSource::Rtti,
			      "exception_names = rtti needs an export shim compiled with RTTI");
		return "std::exception";
#endif
	}
}

template <NameSource Mode, class Types, size_t N, class Body>
xp_status chain(xp_error **err, const char *const *names, Body &body) {
	if constexpr (N == 0) {
		body();
		return XP_OK;
	} else {
		using T = std::tuple_element_t<N - 1, Types>;
		try {
			return chain<Mode, Types, N - 1>(err, names, body);
		} catch (const T &e) {
			if constexpr (std::is_convertible_v<const T *, const std::exception *>) {
				*err = xp_error_new(XP_ERR_EXCEPTION, e.what(),
						    specific_name<Mode>(e, names[N - 1]).c_str(), "");
			} else {
				*err = xp_error_new(XP_ERR_EXCEPTION, "unknown exception", "", "");
			}

			return XP_ERR_EXCEPTION;
		}
	}
}

} // namespace detail

template <NameSource Mode = NameSource::PreferHardcoded, class... Thrown, class Body>
xp_status guard(xp_error **err, std::initializer_list<const char *> names, Body &&body) noexcept {
	*err = nullptr;
	try {
		try {
			return detail::chain<Mode, std::tuple<Thrown...>, sizeof...(Thrown)>(err, names.begin(), body);
		} catch (const Failure &f) {
			*err = xp_error_new(f.kind, f.message.c_str(), "", f.subject.c_str());
			return f.kind;
		} catch (const std::exception &e) {
			*err = xp_error_new(XP_ERR_EXCEPTION, e.what(), detail::generic_name<Mode>(e).c_str(), "");
			return XP_ERR_EXCEPTION;
		} catch (...) {
			*err = xp_error_new(XP_ERR_EXCEPTION, "unknown exception", "", "");
			return XP_ERR_EXCEPTION;
		}
	} catch (...) {
		*err = nullptr;
		return XP_ERR_EXCEPTION;
	}
}

inline xp_str to_str(std::string_view s) { return xp_str{s.data(), s.size()}; }

inline std::string_view view_of(xp_str s) {
	if (s.data == nullptr && s.len != 0) {
		throw Failure{XP_ERR_INVALID_ARGUMENT, "a nonempty string requires data"};
	}

	return std::string_view(s.data != nullptr ? s.data : "", s.len);
}

struct BorrowSource;

class ResultStorage {
public:
	struct CallbackParent {
		std::shared_ptr<const BorrowSource> source;
		bool writable = false;
	};

private:
	std::vector<CallbackParent> parents_;
	std::deque<std::string> storage_;
	std::vector<std::shared_ptr<void>> buffers_;
	std::vector<std::function<void()>> writebacks_;
	std::vector<const void *> write_targets_;

public:
	void remember_parent(size_t index, std::shared_ptr<const BorrowSource> source, bool writable) {
		if (parents_.size() <= index) {
			parents_.resize(index + 1);
		}

		parents_[index] = {std::move(source), writable};
	}

	CallbackParent callback_parent(size_t index) const {
		return index < parents_.size() ? parents_[index] : CallbackParent{};
	}

	void check_write_target(const void *address) {
		if (std::find(write_targets_.begin(), write_targets_.end(), address) != write_targets_.end()) {
			throw Failure{XP_ERR_UNSUPPORTED, "writable callback arguments share the same storage"};
		}

		write_targets_.push_back(address);
	}

	void add_writeback(std::function<void()> write) { writebacks_.push_back(std::move(write)); }

	void write_back() {
		for (const auto &write : writebacks_) {
			write();
		}
	}

	xp_str copy(std::string_view value) { return to_str(storage_.emplace_back(value)); }

	// Takes over a value the caller has finished with, keeping it as long as this storage.
	template <class T> T &hold(T &&value) {
		auto owned = std::make_shared<T>(std::forward<T>(value));
		T &held = *owned;
		buffers_.emplace_back(std::move(owned));
		return held;
	}

	template <class T> T *allocate(size_t count) {
		auto buffer = std::make_unique<T[]>(count);
		T *data = buffer.get();
		buffers_.emplace_back(std::move(buffer));
		return data;
	}
};

class ProgramStorage {
	std::mutex mutex_;
	ResultStorage storage_;

public:
	template <class T> T *allocate(size_t count) {
		std::lock_guard<std::mutex> lock(mutex_);
		return storage_.allocate<T>(count);
	}
};

inline ProgramStorage &program_storage() {
	static ProgramStorage *const storage = new ProgramStorage; // deliberately leaked
	return *storage;
}

template <class Box> xp_release release_of(std::unique_ptr<Box> box) {
	xp_release out{[](void *ctx) { delete static_cast<Box *>(ctx); }, box.get()};
	box.release();
	return out;
}

template <class T> T array_element(const xp_array &array, size_t index) {
	size_t physical;
	if (array.data == nullptr || !xp_array_index(&array, index, &physical) ||
	    physical > (SIZE_MAX - sizeof(T)) / sizeof(T)) {
		throw Failure{XP_ERR_INVALID_ARGUMENT, "collection index exceeds the backing buffer"};
	}

	T value;
	::memcpy(&value, static_cast<const unsigned char *>(array.data) + physical * sizeof(T), sizeof(T));
	return value;
}

inline size_t array_size(const xp_array &array, xp_dtype dtype) {
	if (array.rank != 1 || array.shape == nullptr || array.strides == nullptr || array.dtype != dtype) {
		throw Failure{XP_ERR_INVALID_ARGUMENT, "expected a rank-one collection with the declared element type"};
	}

	return array.shape[0];
}

template <class Integer> void check_covers(size_t size, Integer extent) {
	if constexpr (std::is_signed_v<Integer>) {
		if (extent < 0) {
			throw Failure{XP_ERR_INVALID_ARGUMENT, "a buffer's extent parameter is negative"};
		}
	}

	if (static_cast<uint64_t>(extent) > size) {
		throw Failure{XP_ERR_INVALID_ARGUMENT, "a buffer is shorter than the extent its contract declares"};
	}
}

inline void check_extent(size_t size, size_t extent) {
	if (size != extent) {
		throw Failure{XP_ERR_INVALID_ARGUMENT, "collection has the wrong extent"};
	}
}

// Input has already passed the rank and dtype check. Ignore advertised flags
// and verify the layout.
template <class Native, class Abi> const Native *array_data(const xp_array &array) {
	if constexpr (std::is_same_v<Native, Abi>) {
		const void *data = xp_array_dense_data(&array, sizeof(Native));
		if (reinterpret_cast<uintptr_t>(data) % alignof(Native) == 0) {
			return static_cast<const Native *>(data);
		}
	}

	return nullptr;
}

inline void check_accessor(xp_status status, xp_error *error) {
	std::unique_ptr<xp_error, decltype(&xp_error_free)> details(error, xp_error_free);
	if (status != XP_OK) {
		throw Failure{XP_ERR_INVALID_ARGUMENT, "collection accessor failed"};
	}
}

inline size_t accessor_size(const xp_accessor &accessor) {
	if (accessor.size == nullptr || accessor.get == nullptr) {
		throw Failure{XP_ERR_INVALID_ARGUMENT, "collection accessor requires size and get callbacks"};
	}

	size_t size = 0;
	xp_error *error = nullptr;
	const auto status = accessor.size(accessor.ctx, &size, &error);
	check_accessor(status, error);
	return size;
}

template <class T> T accessor_element(const xp_accessor &accessor, size_t index) {
	T value{};
	xp_error *error = nullptr;
	const auto status = accessor.get(accessor.ctx, index, &value, &error);
	check_accessor(status, error);
	return value;
}

template <class T> xp_accessor collection_accessor(T *data, size_t size, ResultStorage &storage) {
	struct Buffer {
		T *data;
		size_t size;
	};

	auto *buffer = storage.allocate<Buffer>(1);
	*buffer = {data, size};
	return {
	    buffer,
	    [](void *ctx, size_t *out, xp_error **err) -> xp_status {
		    if (err) {
			    *err = nullptr;
		    }

		    if (!out) {
			    return XP_ERR_INVALID_ARGUMENT;
		    }

		    *out = static_cast<Buffer *>(ctx)->size;
		    return XP_OK;
	    },
	    [](void *ctx, size_t index, void *out, xp_error **err) -> xp_status {
		    if (err) {
			    *err = nullptr;
		    }

		    const auto &buffer = *static_cast<Buffer *>(ctx);
		    if (!out || index >= buffer.size) {
			    return XP_ERR_INVALID_ARGUMENT;
		    }

		    ::memcpy(out, buffer.data + index, sizeof(T));
		    return XP_OK;
	    },
	    {nullptr, nullptr},
	};
}

template <class T> xp_array collection_array(T *data, size_t size, xp_dtype dtype, ResultStorage &storage) {
	auto *shape = storage.allocate<size_t>(1);
	auto *strides = storage.allocate<ptrdiff_t>(1);
	*shape = size;
	*strides = 1;
	return {
	    data,
	    dtype,
	    1,
	    shape,
	    strides,
	    0,
	    alignof(T),
	    size,
	    XP_ARRAY_READONLY | XP_ARRAY_CONTIGUOUS | XP_ARRAY_FORTRAN,
	    {nullptr, nullptr},
	};
}

// A signature without the const that a callable type may put on it.
template <class Signature> struct plain_signature {
	using type = Signature;
};
template <class Result, class... Args> struct plain_signature<Result(Args...) const> {
	using type = Result(Args...);
};

// What a callable shape calls, and the type that owns a callback converted for it.
template <class Native, class Shape = typename adapt<Native>::shape> struct callable_traits;
template <class Native, class S> struct callable_traits<Native, shapes::function<S>> {
	using signature = typename plain_signature<S>::type;
	using owner = Native;
};
template <class Native, class S> struct callable_traits<Native, shapes::function_view<S>> {
	using signature = typename plain_signature<S>::type;
	using owner = std::function<signature>;
};

template <class Native, class Abi, class Codec, class Signature = typename callable_traits<Native>::signature>
struct Callback;

// Lays the library's view over a callback that lasts for the call.
template <class View, class Function> View lend(Function &function) {
	return function ? View(adapt<View>::over(function)) : View{};
}

template <class Native, class Result, class... Args, class AbiResult, class... AbiArgs, class Codec>
struct Callback<Native, AbiResult(AbiArgs...), Codec, Result(Args...)> {
	using Function = typename callable_traits<Native>::owner;
	using ResultValue = std::conditional_t<std::is_void_v<Result>, bool, Result>;

	static void check(xp_status status, xp_error *error) {
		std::unique_ptr<xp_error, decltype(&xp_error_free)> owned(error, &xp_error_free);
		if (status != XP_OK) {
			throw Failure{static_cast<xp_error_kind>(status),
				      error && error->message ? error->message : "callback failed"};
		}
	}

	struct Reply {
		std::optional<ResultValue> value;
		ResultStorage *retained = nullptr;
		ResultStorage *arguments = nullptr;
	};

	static xp_status receive(void *context, const void *value, xp_error **error) {
		if constexpr (std::is_void_v<Result>) {
			return XP_ERR_INVALID_ARGUMENT;
		} else {
			return guard(error, {}, [&] {
				auto &reply = *static_cast<Reply *>(context);
				if (reply.value) {
					throw Failure{XP_ERR_INVALID_ARGUMENT, "callback supplied multiple results"};
				}

				reply.value.emplace(Codec::decode_result(*static_cast<const AbiResult *>(value),
									 *reply.retained, *reply.arguments));
			});
		}
	}

	template <size_t... I>
	static Result call(xp_callback callback, ResultStorage &retained, std::index_sequence<I...>, Args... args) {
		ResultStorage storage;
		std::tuple<AbiArgs...> converted{};
		(Codec::encode_arg(std::integral_constant<size_t, I>{}, args, std::get<I>(converted), storage), ...);
		const std::array<const void *, sizeof...(Args)> pointers{&std::get<I>(converted)...};
		xp_error *error = nullptr;
		Reply reply;
		reply.retained = &retained;
		reply.arguments = &storage;
		const auto status = callback.fn(callback.userdata, pointers.data(),
						std::is_void_v<Result> ? nullptr : &receive, &reply, &error);
		check(status, error);
		if constexpr (!std::is_void_v<Result>) {
			if (!reply.value) {
				throw Failure{XP_ERR_INVALID_ARGUMENT, "callback omitted its result"};
			}

			return std::move(*reply.value);
		}
	}

	static Function from_c(xp_callback callback) {
		if (callback.fn == nullptr) {
			return {};
		}

		if ((callback.retain == nullptr) != (callback.release == nullptr)) {
			throw Failure{XP_ERR_INVALID_ARGUMENT, "callback retain and release must be paired"};
		}

		if (callback.retain) {
			callback.retain(callback.userdata);
		}

		std::shared_ptr<void> owner(callback.userdata, [release = callback.release](void *data) {
			if (release) {
				release(data);
			}
		});

		auto retained = std::make_shared<ResultStorage>();
		return adapt<Function>::build(
		    [callback, owner = std::move(owner), retained = std::move(retained)](Args... args) -> Result {
			    return call(callback, *retained, std::index_sequence_for<Args...>{},
					std::forward<Args>(args)...);
		    });
	}

	struct State {
		Function function;
		std::atomic<size_t> references{1};
	};

	template <size_t... I>
	static void invoke(State *state, const void *const *args, xp_callback_sink sink, void *context,
			   std::index_sequence<I...>) {
		ResultStorage inputs;
		auto call = [&]() -> Result {
			return state->function(Codec::decode_arg(std::integral_constant<size_t, I>{},
								 *static_cast<const AbiArgs *>(args[I]), inputs)...);
		};

		if constexpr (std::is_void_v<Result>) {
			call();
			inputs.write_back();
		} else {
			if (sink == nullptr) {
				throw Failure{XP_ERR_INVALID_ARGUMENT, "callback requires a result sink"};
			}

			ResultStorage storage;
			AbiResult result{};
			Codec::encode_result(call(), result, storage, inputs);
			inputs.write_back();
			xp_error *error = nullptr;
			const auto status = sink(context, &result, &error);
			check(status, error);
		}
	}

	static xp_callback to_c(Function function) {
		if (adapt<Function>::empty(function)) {
			return {};
		}

		return {
		    [](void *data, const void *const *args, xp_callback_sink sink, void *context, xp_error **error) {
			    return guard(error, {}, [&] {
				    invoke(static_cast<State *>(data), args, sink, context,
					   std::index_sequence_for<Args...>{});
			    });
		    },

		    new State{std::move(function)},
		    [](void *data) { ++static_cast<State *>(data)->references; },
		    [](void *data) {
			    auto *state = static_cast<State *>(data);
			    if (--state->references == 0) {
				    delete state;
			    }
		    },
		};
	}
};

struct PinToken;

struct PinState {
	std::shared_ptr<void> doomed;

	std::vector<PinToken> *outgoing = nullptr;

	std::size_t holders = 0;

	bool released = false;
};

inline void pin_graph_changed(std::shared_ptr<PinState> state);

struct PinToken {
	std::shared_ptr<PinState> state;
	std::shared_ptr<const void> hold;

	PinToken() = default;

	PinToken(std::shared_ptr<PinState> s, std::shared_ptr<const void> h) : state(std::move(s)), hold(std::move(h)) {
		if (state) {
			++state->holders;
		}
	}

	PinToken(const PinToken &other) : state(other.state), hold(other.hold) {
		if (state) {
			++state->holders;
		}
	}

	PinToken(PinToken &&) noexcept = default;

	PinToken &operator=(PinToken other) noexcept {
		std::swap(state, other.state);
		std::swap(hold, other.hold);
		return *this;
	}

	~PinToken() {
		if (state) {
			--state->holders;
			if (state->released) {
				pin_graph_changed(std::move(state));
			}
		}
	}

	explicit operator bool() const { return state != nullptr || hold != nullptr; }
};

struct BorrowSource {
	std::shared_ptr<const BorrowSource> parent;
	std::function<std::shared_ptr<const void>()> weak_object;
	bool weak = false;
	bool valid = true;

	std::function<PinToken()> pin_root;
	std::vector<ResultStorage> *retained = nullptr;
	std::vector<PinToken> *pinned = nullptr;
};

template <class T> struct Slot {
	enum class Kind { Owned, Shared, Weak, Borrowed } kind = Kind::Borrowed;
	std::vector<ResultStorage> retained;
	std::vector<PinToken> pinned;
	std::shared_ptr<PinState> pins;
	std::unique_ptr<T> owned;
	std::shared_ptr<T> shared;
	std::function<std::shared_ptr<T>()> weak;
	std::shared_ptr<BorrowSource> source;
	T *borrowed = nullptr;

	bool writable = true;
	bool taken = false;

	~Slot() {
		if (pins) {
			pins->outgoing = nullptr;
		}

		invalidate_borrows();
	}

	std::shared_ptr<PinState> pin_state() {
		if (!pins) {
			pins = std::make_shared<PinState>();
			pins->outgoing = &pinned;
		}

		return pins;
	}

	void invalidate_borrows() {
		if (source) {
			source->valid = false;
		}
	}
};

template <class T> struct Pin {
	std::shared_ptr<const void> hold;
	std::shared_ptr<const BorrowSource> source;
	std::vector<ResultStorage> *retained = nullptr;
	std::vector<PinToken> *pinned = nullptr;
	std::shared_ptr<PinState> (*pin_slot)(void *) = nullptr;
	std::shared_ptr<const BorrowSource> root;
	T *ptr = nullptr;

	bool writable = true;
	bool borrowed = false;
	void *slot = nullptr;

	PinToken keep_alive() const {
		if (ptr == nullptr) {
			return {};
		}

		if (borrowed) {
			if (!root || !root->valid || !root->pin_root) {
				throw Failure{XP_ERR_INVALID_ARGUMENT,
					      "a borrowed handle cannot be kept by another object "
					      "unless it was borrowed from a "
					      "handle that owns its object"};
			}

			PinToken token = root->pin_root();
			token.hold = hold;
			return token;
		}

		return PinToken(pin_slot != nullptr ? pin_slot(slot) : nullptr, hold);
	}

	T &operator*() const { return *ptr; }
	T *operator->() const { return ptr; }
};

namespace detail {

template <class T> xp_handle make(Slot<T> *slot, const xp_type_info *type) { return xp_handle{slot, type}; }

template <class T> Slot<T> &slot_of(xp_handle h, const xp_type_info *expected) {
	if (h.ptr == nullptr) {
		throw Failure{XP_ERR_NULL_DEREF, std::string("the ") + expected->name + " handle is null or released"};
	}

	if (h.type != expected) {
		throw Failure{XP_ERR_WRONG_TYPE, std::string("a handle of class ") +
						     (h.type != nullptr ? h.type->name : "(none)") +
						     " was passed where " + expected->name + " was expected"};
	}

	return *static_cast<Slot<T> *>(h.ptr);
}

template <class T> void require_free_of_retained(const Slot<T> &slot, const xp_type_info *expected) {
	if (!slot.retained.empty() || !slot.pinned.empty()) {
		throw Failure{XP_ERR_INVALID_ARGUMENT, std::string("this ") + expected->name +
							   " keeps pointers to storage or to other objects, which "
							   "only its handle holds alive, so it "
							   "cannot be handed to the provider"};
	}
}

template <class T> Slot<T> &live_slot(xp_handle h, const xp_type_info *expected) {
	Slot<T> &slot = slot_of<T>(h, expected);
	if (slot.taken) {
		throw Failure{XP_ERR_NULL_DEREF,
			      std::string("the ") + expected->name + " object was handed to the provider and is gone"};
	}

	return slot;
}

} // namespace detail

// Bulk copies, for the sequences whose adapter has contiguous storage. False if it has none.
template <class X, class T, class = void> struct has_copy : std::false_type {};
template <class X, class T>
struct has_copy<X, T, std::void_t<decltype(adapt<X>::copy(std::declval<const T *>(), size_t{}))>> : std::true_type {};

template <class X, class = void> struct has_data : std::false_type {};
template <class X>
struct has_data<X, std::void_t<decltype(adapt<X>::data(std::declval<const X &>()))>> : std::true_type {};

template <class X, class T> bool copy_in(X &out, const T *data, size_t size) {
	if constexpr (has_copy<X, T>::value) {
		out = adapt<X>::copy(data, size);
		return true;
	} else {
		return false;
	}
}

template <class X, class T> bool copy_out(const X &value, T *out) {
	if constexpr (has_data<X>::value) {
		if (const size_t size = adapt<X>::size(value); size != 0) {
			::memcpy(out, adapt<X>::data(value), size * sizeof(T));
		}

		return true;
	} else {
		return false;
	}
}

template <class Shape> struct is_sequence_shape : std::false_type {};
template <class T, size_t E> struct is_sequence_shape<shapes::sequence<T, E>> : std::true_type {};

template <class X, class = void> struct has_sequence_adapter : std::false_type {};
template <class X>
struct has_sequence_adapter<X, std::void_t<typename adapt<X>::shape>> : is_sequence_shape<typename adapt<X>::shape> {};

template <class T, class = void> struct is_resizable_sequence : std::false_type {};
template <class T>
struct is_resizable_sequence<T, std::void_t<decltype(std::declval<T &>().resize(size_t{}))>>
    : std::bool_constant<!std::is_same_v<T, std::string>> {};

template <class X> size_t length_of(const X &value) {
	if constexpr (has_sequence_adapter<X>::value) {
		return adapt<X>::size(value);
	} else {
		return value.size();
	}
}

// The library may index a sequence it passed out by the length it had, so a callback can't change it.
template <class T> void write_back(T &target, T value) {
	if constexpr (has_sequence_adapter<T>::value || is_resizable_sequence<T>::value) {
		const size_t before = length_of(target);
		if (before != 0 && before != length_of(value)) {
			throw Failure{XP_ERR_INVALID_ARGUMENT, "a callback changed the length of " +
								   std::to_string(before) + " elements to " +
								   std::to_string(length_of(value))};
		}
	}

	target = std::move(value);
}

template <class C> void assign_container(C &target, const C &values) { target = values; }

template <class T, class... Args> std::unique_ptr<T> construct(Args &&...args) {
	if constexpr (std::is_constructible_v<T, Args...>) {
		return std::make_unique<T>(std::forward<Args>(args)...);
	} else {
		throw Failure{XP_ERR_UNSUPPORTED, "the native constructor call is ambiguous or inaccessible"};
	}
}

// The handle table holds std pointers, so a library's own pointer travels inside one. This records which, to give
// the library back its own pointer. It needs no RTTI, which such libraries often build without.
template <class Pointer, class T> struct Originals {
	struct Entry {
		std::weak_ptr<T> owner;
		std::weak_ptr<Pointer> original;
	};

	std::mutex mutex;
	std::unordered_multimap<const T *, Entry> entries;

	// Never destroyed: a handle may be released during exit.
	static Originals &get() {
		static auto *originals = new Originals;
		return *originals;
	}
};

template <class Pointer, class T> struct Held {
	std::shared_ptr<Pointer> pointer;
	T *object;

	void operator()(const void *) {
		pointer.reset();
		auto &originals = Originals<Pointer, T>::get();
		const std::lock_guard<std::mutex> lock(originals.mutex);
		auto [entry, end] = originals.entries.equal_range(object);
		while (entry != end) {
			entry = entry->second.owner.expired() ? originals.entries.erase(entry) : std::next(entry);
		}
	}
};

template <class Pointer> auto to_shared(Pointer pointer) {
	using T = std::remove_pointer_t<decltype(adapt<Pointer>::get(pointer))>;
	if constexpr (std::is_same_v<Pointer, std::shared_ptr<T>>) {
		return pointer;
	} else {
		T *object = adapt<Pointer>::get(pointer);
		if (object == nullptr) {
			return std::shared_ptr<T>();
		}

		auto original = std::make_shared<Pointer>(std::move(pointer));
		std::shared_ptr<T> shared(object, Held<Pointer, T>{original, object});
		auto &originals = Originals<Pointer, T>::get();
		const std::lock_guard<std::mutex> lock(originals.mutex);
		originals.entries.emplace(object, typename Originals<Pointer, T>::Entry{shared, original});
		return shared;
	}
}

template <class Pointer, class T, class = void> struct has_share : std::false_type {};
template <class Pointer, class T>
struct has_share<Pointer, T, std::void_t<decltype(adapt<Pointer>::share(std::declval<std::shared_ptr<T>>()))>>
    : std::true_type {};

template <class Pointer, class T> Pointer from_shared(std::shared_ptr<T> object) {
	if constexpr (std::is_same_v<Pointer, std::shared_ptr<T>>) {
		return object;
	} else {
		if (!object) {
			return Pointer{};
		}

		{
			auto &originals = Originals<Pointer, T>::get();
			const std::lock_guard<std::mutex> lock(originals.mutex);
			auto [entry, end] = originals.entries.equal_range(object.get());
			for (; entry != end; ++entry) {
				const auto &owner = entry->second.owner;
				if (!owner.owner_before(object) && !object.owner_before(owner)) {
					if (const auto original = entry->second.original.lock()) {
						return *original;
					}
				}
			}
		}

		if constexpr (has_share<Pointer, T>::value) {
			return adapt<Pointer>::share(std::move(object));
		} else {
			throw Failure{XP_ERR_INVALID_ARGUMENT,
				      "the library's pointer type cannot take over an object it did not hand out"};
		}
	}
}

template <class Pointer> auto to_unique(Pointer pointer) {
	using T = std::remove_pointer_t<decltype(adapt<Pointer>::release(pointer))>;
	return std::unique_ptr<T>(adapt<Pointer>::release(pointer));
}

template <class Pointer, class T> Pointer from_unique(std::unique_ptr<T> object) {
	return adapt<Pointer>::adopt(object.release());
}

template <class T> xp_handle new_owned(std::unique_ptr<T> object, const xp_type_info *type) {
	if (!object) {
		return xp_handle{nullptr, type};
	}

	auto *slot = new Slot<T>;
	slot->kind = Slot<T>::Kind::Owned;
	slot->owned = std::move(object);
	return detail::make(slot, type);
}

template <class T> xp_handle new_value(T &&value, const xp_type_info *type) {
	return new_owned(std::make_unique<std::decay_t<T>>(std::move_if_noexcept(value)), type);
}

template <class T> xp_handle new_shared(std::shared_ptr<T> object, const xp_type_info *type) {
	if (!object) {
		return xp_handle{nullptr, type};
	}

	auto *slot = new Slot<T>;
	slot->kind = Slot<T>::Kind::Shared;
	slot->shared = std::move(object);
	return detail::make(slot, type);
}

// A weak slot holds how to lock the pointer, whichever library's it is.
template <class Weak> xp_handle new_weak(Weak object, const xp_type_info *type) {
	using T = typename decltype(to_shared(adapt<Weak>::lock(object)))::element_type;
	auto *slot = new Slot<T>;
	slot->kind = Slot<T>::Kind::Weak;
	slot->weak = [object = std::move(object)] { return to_shared(adapt<Weak>::lock(object)); };
	return detail::make(slot, type);
}

template <class T>
xp_handle new_borrowed(T *object, const xp_type_info *type, std::shared_ptr<const BorrowSource> parent = {},
		       bool writable = true) {
	if (object == nullptr) {
		return xp_handle{nullptr, type};
	}

	using Value = std::remove_const_t<T>;
	auto slot = std::make_unique<Slot<Value>>();
	slot->borrowed = const_cast<Value *>(object);
	slot->writable = writable && !std::is_const_v<T>;
	if (parent) {
		slot->source = std::make_shared<BorrowSource>();
		slot->source->parent = std::move(parent);
	}

	return detail::make(slot.release(), type);
}

// What a collection of handles keeps of each element.
template <bool Shared, class V> struct Stored {
	using type = V;
};
template <class V> struct Stored<true, V> {
	using type = decltype(to_shared(std::declval<V>()));
};

template <bool Shared, class Sequence>
xp_accessor handle_accessor(const Sequence &values, const xp_type_info *type, ResultStorage &storage,
			    std::shared_ptr<const BorrowSource> parent = {}, bool writable = true) {
	using T = typename Stored<Shared, typename Sequence::value_type>::type;
	struct Buffer {
		std::vector<T> values;
		const xp_type_info *type;
		std::shared_ptr<const BorrowSource> parent;
		bool writable;
	};

	auto *buffer = storage.allocate<Buffer>(1);
	*buffer = {{}, type, std::move(parent), writable};
	for (const auto &value : values) {
		if constexpr (Shared) {
			buffer->values.push_back(to_shared(value));
		} else {
			buffer->values.push_back(value);
		}
	}
	return {
	    buffer,
	    [](void *ctx, size_t *out, xp_error **err) -> xp_status {
		    if (err) {
			    *err = nullptr;
		    }

		    if (!out) {
			    return XP_ERR_INVALID_ARGUMENT;
		    }

		    *out = static_cast<const Buffer *>(ctx)->values.size();
		    return XP_OK;
	    },
	    [](void *ctx, size_t index, void *out, xp_error **err) -> xp_status {
		    return guard(err, {}, [&] {
			    const auto &source = *static_cast<const Buffer *>(ctx);
			    if (!out || index >= source.values.size()) {
				    throw Failure{XP_ERR_INVALID_ARGUMENT, "invalid handle collection read"};
			    }

			    auto &handle = *static_cast<xp_handle *>(out);
			    if constexpr (Shared) {
				    const auto &value = source.values[index];
				    if (source.parent) {
					    handle =
						new_borrowed(value.get(), source.type, source.parent, source.writable);
					    if (handle.ptr) {
						    using Object = typename T::element_type;
						    static_cast<Slot<Object> *>(handle.ptr)->shared = value;
					    }
				    } else {
					    handle = new_shared(value, source.type);
				    }
			    } else {
				    handle = new_value(source.values[index], source.type);
			    }
		    });
	    },
	    {nullptr, nullptr},
	};
}

template <class Vector>
xp_accessor borrowed_accessor(Vector &values, const xp_type_info *type, ResultStorage &storage,
			      std::shared_ptr<const BorrowSource> parent, bool writable) {
	using Item = typename std::remove_const_t<Vector>::value_type;
	using Object = std::conditional_t<std::is_pointer_v<Item>, std::remove_pointer_t<Item>,
					  std::conditional_t<std::is_const_v<Vector>, const Item, Item>>;
	if (!parent) {
		throw Failure{XP_ERR_INVALID_ARGUMENT, "borrowed handle collection has no live parent"};
	}

	struct Buffer {
		std::vector<Object *> pointers;
		const xp_type_info *type;
		std::shared_ptr<const BorrowSource> parent;
		bool writable;
	};

	auto &buffer = *storage.allocate<Buffer>(1);
	buffer.type = type;
	buffer.parent = std::move(parent);
	buffer.writable = writable;
	buffer.pointers.reserve(values.size());
	for (auto &value : values) {
		if constexpr (std::is_pointer_v<Item>) {
			buffer.pointers.push_back(value);
		} else {
			buffer.pointers.push_back(std::addressof(value));
		}
	}

	return {
	    &buffer,
	    [](void *ctx, size_t *out, xp_error **err) -> xp_status {
		    if (err) {
			    *err = nullptr;
		    }

		    if (!out) {
			    return XP_ERR_INVALID_ARGUMENT;
		    }

		    *out = static_cast<Buffer *>(ctx)->pointers.size();
		    return XP_OK;
	    },
	    [](void *ctx, size_t i, void *out, xp_error **err) -> xp_status {
		    return guard(err, {}, [&] {
			    const auto &buffer = *static_cast<const Buffer *>(ctx);
			    if (!out || i >= buffer.pointers.size()) {
				    throw Failure{XP_ERR_INVALID_ARGUMENT, "invalid borrowed collection read"};
			    }

			    *static_cast<xp_handle *>(out) =
				new_borrowed(buffer.pointers[i], buffer.type, buffer.parent, buffer.writable);
		    });
	    },
	    {nullptr, nullptr},
	};
}

template <class T> void retain_in(xp_handle h, ResultStorage &&storage) {
	if (h.ptr != nullptr) {
		static_cast<Slot<T> *>(h.ptr)->retained.push_back(std::move(storage));
	}
}

template <class T> void retain_pins_in(xp_handle h, std::vector<PinToken> &&tokens) {
	if (h.ptr != nullptr) {
		auto &pinned = static_cast<Slot<T> *>(h.ptr)->pinned;
		for (auto &token : tokens) {
			pinned.push_back(std::move(token));
		}
	}
}

inline void retain_forever(std::vector<PinToken> &&tokens) {
	static auto *const forever = new std::vector<PinToken>;
	static std::mutex mutex;
	std::lock_guard<std::mutex> lock(mutex);
	for (auto &token : tokens) {
		forever->push_back(std::move(token));
	}
}

inline void pin_collect(const std::shared_ptr<PinState> &changed) {
	if (!changed->released) {
		return;
	}

	std::vector<std::shared_ptr<PinState>> nodes;
	std::map<const PinState *, size_t> index;
	std::vector<std::shared_ptr<PinState>> stack{changed};
	while (!stack.empty()) {
		auto state = std::move(stack.back());
		stack.pop_back();
		if (!index.emplace(state.get(), nodes.size()).second) {
			continue;
		}

		nodes.push_back(state);
		if (state->outgoing != nullptr) {
			for (const PinToken &token : *state->outgoing) {
				if (token.state) {
					stack.push_back(token.state);
				}
			}
		}
	}

	std::vector<size_t> internal(nodes.size(), 0);
	std::vector<std::vector<size_t>> edges(nodes.size());
	for (size_t i = 0; i < nodes.size(); i++) {
		if (nodes[i]->outgoing != nullptr) {
			for (const PinToken &token : *nodes[i]->outgoing) {
				if (token.state) {
					const size_t to = index[token.state.get()];
					++internal[to];
					edges[i].push_back(to);
				}
			}
		}
	}

	std::vector<bool> live(nodes.size(), false);
	std::vector<size_t> work;
	for (size_t i = 0; i < nodes.size(); i++) {
		if (!nodes[i]->released || nodes[i]->holders != internal[i]) {
			live[i] = true;
			work.push_back(i);
		}
	}

	while (!work.empty()) {
		const size_t at = work.back();
		work.pop_back();
		for (size_t to : edges[at]) {
			if (!live[to]) {
				live[to] = true;
				work.push_back(to);
			}
		}
	}

	std::vector<size_t> pending(nodes.size(), 0);
	size_t remaining = 0;
	for (size_t i = 0; i < nodes.size(); i++) {
		if (live[i]) {
			continue;
		}

		remaining++;
		for (size_t to : edges[i]) {
			if (!live[to]) {
				++pending[to];
			}
		}
	}

	std::vector<bool> done(nodes.size(), false);
	while (remaining > 0) {
		size_t pick = nodes.size();
		for (size_t i = 0; i < nodes.size() && pick == nodes.size(); i++) {
			if (!live[i] && !done[i] && pending[i] == 0) {
				pick = i;
			}
		}

		for (size_t i = 0; i < nodes.size() && pick == nodes.size(); i++) {
			if (!live[i] && !done[i]) {
				pick = i; // a cycle: there is no order
			}
		}

		done[pick] = true;
		remaining--;
		for (size_t to : edges[pick]) {
			if (!live[to] && pending[to] > 0) {
				--pending[to];
			}
		}

		auto slot = std::move(nodes[pick]->doomed);
		nodes[pick]->outgoing = nullptr;
		slot.reset();
	}
}

inline void pin_graph_changed(std::shared_ptr<PinState> state) {
	thread_local bool running = false;
	thread_local std::vector<std::shared_ptr<PinState>> queue;
	queue.push_back(std::move(state));
	if (running) {
		return;
	}

	running = true;
	while (!queue.empty()) {
		auto next = std::move(queue.back());
		queue.pop_back();
		try {
			pin_collect(next);
		} catch (...) {
			// a destructor that throws has nowhere to report to
			// TODO(liv): throw? assert?
		}
	}

	running = false;
}

template <class T> void release_handle(xp_handle h, const xp_type_info *expected) {
	if (h.type != expected) {
		throw Failure{XP_ERR_WRONG_TYPE, std::string("release: not a ") + expected->name + " handle"};
	}

	auto *slot = static_cast<Slot<T> *>(h.ptr);
	if (slot != nullptr && slot->pins && slot->pins->holders > 0) {
		auto state = std::move(slot->pins);
		state->released = true;
		state->doomed = std::shared_ptr<void>(slot, [](void *p) { delete static_cast<Slot<T> *>(p); });
		pin_graph_changed(std::move(state));
		return;
	}

	delete slot;
}

template <class T>
Pin<T> pin(xp_handle h, const xp_type_info *expected, bool writable = true, bool track_borrows = false) {
	Slot<T> &slot = detail::live_slot<T>(h, expected);
	if (writable && !slot.writable) {
		throw Failure{XP_ERR_INVALID_ARGUMENT, std::string(expected->name) + " handle is read-only"};
	}

	Pin<T> out;
	out.writable = slot.writable;
	out.slot = &slot;
	out.pin_slot = [](void *s) { return static_cast<Slot<T> *>(s)->pin_state(); };
	switch (slot.kind) {
	case Slot<T>::Kind::Owned:
		out.ptr = slot.owned.get();
		out.retained = &slot.retained;
		out.pinned = &slot.pinned;
		break;
	case Slot<T>::Kind::Shared:
		out.hold = slot.shared;
		out.ptr = slot.shared.get();
		break;
	case Slot<T>::Kind::Weak:
		if (auto locked = slot.weak ? slot.weak() : nullptr) {
			out.ptr = locked.get();
			out.hold = std::move(locked);
		}

		if (out.ptr == nullptr) {
			throw Failure{XP_ERR_NULL_DEREF, std::string("the ") + expected->name + " object has expired"};
		}

		break;
	case Slot<T>::Kind::Borrowed:
		for (std::shared_ptr<const BorrowSource> source = slot.source; source != nullptr;
		     source = source->parent) {
			if (!source->valid || (source->weak && !(out.hold = source->weak_object()))) {
				throw Failure{XP_ERR_NULL_DEREF,
					      std::string("the parent of the ") + expected->name + " handle is gone"};
			}

			if (!out.root && source->pin_root) {
				out.root = source;
			}
		}

		if (slot.shared) {
			if (out.hold) {
				out.hold = std::make_shared<std::pair<std::shared_ptr<const void>, std::shared_ptr<T>>>(
				    std::move(out.hold), slot.shared);
			} else {
				out.hold = slot.shared;
			}
		}

		if (out.root) {
			// An object borrowed from another keeps what it retains in that other,
			// which outlives it.
			out.retained = out.root->retained;
			out.pinned = out.root->pinned;
		}

		out.ptr = slot.borrowed;
		out.borrowed = true;
		break;
	}

	if (track_borrows) {
		if (!slot.source) {
			slot.source = std::make_shared<BorrowSource>();
			slot.source->weak = slot.kind == Slot<T>::Kind::Weak;
			if (slot.source->weak) {
				slot.source->weak_object = slot.weak;
			}

			switch (slot.kind) {
			case Slot<T>::Kind::Owned:
				slot.source->pin_root = [&slot] { return PinToken(slot.pin_state(), nullptr); };
				slot.source->retained = &slot.retained;
				slot.source->pinned = &slot.pinned;
				break;
			case Slot<T>::Kind::Shared:
			case Slot<T>::Kind::Weak: {
				std::function<std::shared_ptr<T>()> lock = slot.weak;
				if (slot.kind == Slot<T>::Kind::Shared) {
					lock = [shared = std::weak_ptr<T>(slot.shared)] { return shared.lock(); };
				}

				slot.source->pin_root = [lock = std::move(lock)] {
					auto object = lock();
					if (!object) {
						throw Failure{XP_ERR_NULL_DEREF, "the object a borrowed handle "
										 "came from has expired"};
					}

					return PinToken(nullptr, object);
				};

				break;
			}
			case Slot<T>::Kind::Borrowed:
				break;
			}
		}

		out.source = slot.source;
	}

	return out;
}

template <class Base, class Derived>
bool try_upcast(xp_handle h, const xp_type_info *actual, bool writable, bool track, Pin<Base> &out) {
	if constexpr (std::is_convertible_v<Derived *, Base *> && !std::is_same_v<Derived, Base>) {
		if (h.type == actual) {
			auto from = pin<Derived>(h, actual, writable, track);
			out.hold = std::move(from.hold);
			out.source = std::move(from.source);
			out.retained = from.retained;
			out.pinned = from.pinned;
			out.pin_slot = from.pin_slot;
			out.root = std::move(from.root);
			out.ptr = static_cast<Base *>(from.ptr);
			out.writable = from.writable;
			out.borrowed = from.borrowed;
			out.slot = from.slot;

			return true;
		}
	}

	return false;
}

template <class T> Pin<T> pin_nullable(xp_handle h, const xp_type_info *expected, bool writable = true) {
	if (h.ptr == nullptr && (h.type == nullptr || h.type == expected)) {
		return Pin<T>{};
	}

	return pin<T>(h, expected, writable);
}

template <class T> xp_callback_handle callback_borrow_descriptor(xp_handle value, bool writable) {
	return {
	    value,
	    writable,
	    [](xp_handle handle, xp_handle *out, xp_error **err) -> xp_status {
		    return guard(err, {}, [&] {
			    if (!out || !handle.type) {
				    throw Failure{XP_ERR_INVALID_ARGUMENT, "invalid callback handle retention"};
			    }

			    const auto &slot = detail::slot_of<T>(handle, handle.type);
			    *out = new_borrowed(slot.borrowed, handle.type, slot.source->parent, slot.writable);
		    });
	    },
	};
}

template <class T>
xp_callback_handle borrow_callback_argument(T *object, const xp_type_info *type, ResultStorage &storage, size_t index) {
	using Value = std::remove_const_t<T>;
	if (object == nullptr) {
		return {};
	}

	struct Scope {
		std::shared_ptr<BorrowSource> life = std::make_shared<BorrowSource>();
		std::unique_ptr<Slot<Value>> slot;
		~Scope() { life->valid = false; }
	};

	auto &scope = *storage.allocate<Scope>(1);
	const auto value = new_borrowed(object, type, scope.life);
	scope.slot.reset(static_cast<Slot<Value> *>(value.ptr));
	storage.remember_parent(index, scope.life, !std::is_const_v<T>);
	return callback_borrow_descriptor<Value>(value, !std::is_const_v<T>);
}

template <class T, class PinValue>
T *pin_callback_argument(xp_callback_handle handle, const xp_type_info *type, bool nullable, ResultStorage &storage,
			 size_t index, PinValue pin_value) {
	using Value = std::remove_const_t<T>;
	if (nullable && handle.value.ptr == nullptr && handle.value.type == nullptr) {
		return nullptr;
	}

	auto &pinned = *storage.allocate<Pin<Value>>(1);
	pinned = pin_value(handle.value, type, !std::is_const_v<T>, true);
	storage.remember_parent(index, pinned.source, pinned.writable);
	return pinned.ptr;
}

template <class T>
T *read_borrowed_callback_result(xp_callback_borrowed in, const xp_type_info *type,
				 ResultStorage::CallbackParent parent) {
	using Value = std::remove_const_t<T>;
	if (!in.handle.value.ptr && !in.handle.value.type) {
		return nullptr;
	}

	if (parent.source) {
		const auto &slot = detail::live_slot<Value>(in.handle.value, type);
		for (auto source = std::shared_ptr<const BorrowSource>(slot.source); source; source = source->parent) {
			if (source == parent.source) {
				return pin<Value>(in.handle.value, type, !std::is_const_v<T>).ptr;
			}
		}
	}

	throw Failure{XP_ERR_INVALID_ARGUMENT, "callback result must be borrowed from its declared argument"};
}

template <class T>
xp_callback_borrowed write_borrowed_callback_result(T *object, const xp_type_info *type, size_t index,
						    ResultStorage::CallbackParent parent, ResultStorage &storage) {
	using Value = std::remove_const_t<T>;
	if (!object) {
		return {{}, index};
	}

	if (!parent.source) {
		throw Failure{XP_ERR_INVALID_ARGUMENT, "callback result has no live parent argument"};
	}

	auto &slot = *storage.allocate<std::unique_ptr<Slot<Value>>>(1);
	const auto value = new_borrowed(object, type, parent.source, parent.writable);
	slot.reset(static_cast<Slot<Value> *>(value.ptr));
	return {callback_borrow_descriptor<Value>(value, parent.writable && !std::is_const_v<T>), index};
}

template <class T> T take_value(xp_handle h, const xp_type_info *expected) {
	if constexpr (std::is_copy_constructible_v<T>) {
		return std::as_const(*pin<T>(h, expected, false));
	} else {
		Slot<T> &slot = detail::live_slot<T>(h, expected);
		if (slot.kind != Slot<T>::Kind::Owned) {
			throw Failure{XP_ERR_INVALID_ARGUMENT,
				      std::string(expected->name) +
					  " cannot be copied, and this handle does not own its object"};
		}

		detail::require_free_of_retained(slot, expected);
		slot.taken = true;
		slot.invalidate_borrows();
		return std::move(*slot.owned);
	}
}

template <class T> std::unique_ptr<T> take_unique(xp_handle h, const xp_type_info *expected) {
	if (h.ptr == nullptr && (h.type == nullptr || h.type == expected)) {
		return {};
	}

	Slot<T> &slot = detail::live_slot<T>(h, expected);
	if (slot.kind != Slot<T>::Kind::Owned) {
		throw Failure{XP_ERR_INVALID_ARGUMENT, std::string("only a handle that owns its ") + expected->name +
							   " can be handed to the provider"};
	}

	detail::require_free_of_retained(slot, expected);
	slot.taken = true;
	slot.invalidate_borrows();
	return std::move(slot.owned);
}

template <class T> std::shared_ptr<T> take_shared(xp_handle h, const xp_type_info *expected) {
	if (h.ptr == nullptr && (h.type == nullptr || h.type == expected)) {
		return {};
	}

	Slot<T> &slot = detail::live_slot<T>(h, expected);
	switch (slot.kind) {
	case Slot<T>::Kind::Owned:
		slot.shared = std::shared_ptr<T>(std::move(slot.owned));
		slot.kind = Slot<T>::Kind::Shared;
		return slot.shared;
	case Slot<T>::Kind::Shared:
		return slot.shared;
	case Slot<T>::Kind::Weak: {
		std::shared_ptr<T> locked = slot.weak();
		if (!locked) {
			throw Failure{XP_ERR_NULL_DEREF, std::string("the ") + expected->name + " object has expired"};
		}

		return locked;
	}
	case Slot<T>::Kind::Borrowed:
		break;
	}

	throw Failure{XP_ERR_INVALID_ARGUMENT,
		      std::string("a borrowed ") + expected->name + " cannot be shared with the provider"};
}

template <bool Shared, class Holder, class T = typename Holder::element_type>
xp_callback_handle own_callback_result(Holder object, const xp_type_info *type, ResultStorage &storage) {
	auto &slot = *storage.allocate<std::unique_ptr<Slot<T>>>(1);
	xp_handle value;
	if constexpr (Shared) {
		value = new_shared(std::move(object), type);
	} else {
		value = new_owned(std::move(object), type);
	}

	slot.reset(static_cast<Slot<T> *>(value.ptr));
	return {
	    value,
	    true,
	    [](xp_handle handle, xp_handle *out, xp_error **err) -> xp_status {
		    return guard(err, {}, [&] {
			    if (!out || !handle.type) {
				    throw Failure{XP_ERR_INVALID_ARGUMENT, "invalid callback handle result"};
			    }

			    if constexpr (Shared) {
				    *out = new_shared(take_shared<T>(handle, handle.type), handle.type);
			    } else {
				    *out = new_owned(take_unique<T>(handle, handle.type), handle.type);
			    }
		    });
	    },
	};
}

template <class Pointer, class T, class = void> struct has_adopt : std::false_type {};
template <class Pointer, class T>
struct has_adopt<Pointer, T, std::void_t<decltype(adapt<Pointer>::adopt(std::declval<T *>()))>> : std::true_type {};

// What a shared-pointer parameter takes from a handle.
template <class Pointer, class T> Pointer take_pointer(xp_handle h, const xp_type_info *expected) {
	if constexpr (has_adopt<Pointer, T>::value) {
		if (h.ptr != nullptr) {
			Slot<T> &slot = detail::live_slot<T>(h, expected);
			if (slot.kind == Slot<T>::Kind::Owned) {
				slot.shared = to_shared(Pointer(adapt<Pointer>::adopt(slot.owned.release())));
				slot.kind = Slot<T>::Kind::Shared;
			}
		}
	}

	return from_shared<Pointer>(take_shared<T>(h, expected));
}

template <class Weak, class T> Weak take_weak(xp_handle h, const xp_type_info *expected) {
	using Strong = decltype(adapt<Weak>::lock(std::declval<const Weak &>()));
	Slot<T> &slot = detail::live_slot<T>(h, expected);
	std::shared_ptr<T> object = slot.kind == Slot<T>::Kind::Weak ? slot.weak() : take_shared<T>(h, expected);
	return object ? Weak(adapt<Weak>::watch(from_shared<Strong>(std::move(object)))) : Weak{};
}

} // namespace xport

#endif
