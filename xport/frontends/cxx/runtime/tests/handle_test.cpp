#include <cstdio>
#include <memory>
#include <string>

#include "xport_cxx.hpp"

static int failures = 0;

static void check(bool ok, const char *what) {
	if (!ok) {
		std::fprintf(stderr, "FAILED: %s\n", what);
		failures++;
	}
}

struct Counter {
	static inline int alive = 0;
	int value;
	explicit Counter(int v) : value(v) { alive++; }
	Counter(const Counter &other) : value(other.value) { alive++; }
	~Counter() { alive--; }
};

struct Gadget {};

struct Tally : Counter {
	using Counter::Counter;
};

struct MoveOnly {
	std::unique_ptr<int> p = std::make_unique<int>(5);
};

static const xp_type_info counter_type = {"Counter", 1, 0, nullptr};
static const xp_type_info gadget_type = {"Gadget", 2, 0, nullptr};
static const xp_type_info move_only_type = {"MoveOnly", 3, 0, nullptr};
static const xp_type_info tally_type = {"Tally", 4, 0, nullptr};

template <class Body> static xp_status failure_of(Body &&body) {
	xp_error *err = nullptr;
	const xp_status status = xport::guard(&err, {}, body);
	xp_error_free(err);
	return status;
}

static void write_back_lengths() {
	std::vector<int> fixed = {1, 2};
	check(failure_of([&] { xport::write_back(fixed, {3}); }) == XP_ERR_INVALID_ARGUMENT && fixed.size() == 2,
	      "a callback can't shorten a filled vector");
	std::vector<int> empty;
	xport::write_back(empty, {3});
	std::string text = "a";
	xport::write_back(text, std::string("abc"));
	std::set<int> set = {1, 2};
	xport::write_back(set, {3});
	check(empty.size() == 1 && text == "abc" && set.size() == 1, "empty vectors, strings and sets take any length");
}

// A library's own shared pointer, with no way to adopt a std::shared_ptr.
template <class T> struct Theirs {
	std::shared_ptr<T> inner;
};

template <class T> struct xport::adapt<Theirs<T>> {
	using shape = xport::shapes::shared<T>;
	static T *get(const Theirs<T> &pointer) { return pointer.inner.get(); }
};

// A count kept in the object, which can take over an object that has no owner.
struct Intrusive {
	std::shared_ptr<int> inner;
};

template <> struct xport::adapt<Intrusive> {
	using shape = xport::shapes::shared<int>;
	static int *get(const Intrusive &pointer) { return pointer.inner.get(); }
	static Intrusive adopt(int *object) { return {std::shared_ptr<int>(object)}; }
};

static const xp_type_info int_type = {"int", 5, 0, nullptr};

static void adopted_pointers() {
	xp_handle h = xport::new_owned(std::make_unique<int>(7), &int_type);
	const Intrusive first = xport::take_pointer<Intrusive, int>(h, &int_type);
	const Intrusive second = xport::take_pointer<Intrusive, int>(h, &int_type);
	check(*first.inner == 7 && first.inner == second.inner, "an owned object is adopted once");
	xport::release_handle<int>(h, &int_type);
}

static void foreign_pointers() {
	const auto object = std::make_shared<int>(1);
	std::shared_ptr<int> carried = xport::to_shared(Theirs<int>{object});
	check(carried.get() == object.get() && object.use_count() == 2, "a library's pointer is kept alive");
	check(xport::from_shared<Theirs<int>>(carried).inner == object, "and handed back as it was");
	check(failure_of([&] { xport::from_shared<Theirs<int>>(object); }) == XP_ERR_INVALID_ARGUMENT,
	      "one it did not hand out cannot be taken over");
	carried.reset();
	check(object.use_count() == 1, "dropping the last copy drops the library's pointer");
}

int main() {
	write_back_lengths();
	foreign_pointers();
	adopted_pointers();
	{
		xp_handle h = xport::new_owned(std::make_unique<Counter>(3), &counter_type);
		check(h.type == &counter_type && h.ptr != nullptr, "an owned handle");
		check(xport::pin<Counter>(h, &counter_type)->value == 3, "pin reaches the object");
		check(xport::take_value<Counter>(h, &counter_type).value == 3 && Counter::alive == 2,
		      "by value copies, the handle keeps its object");
		check(failure_of([&] { xport::pin<Gadget>(h, &gadget_type); }) == XP_ERR_WRONG_TYPE,
		      "a handle of another class is a wrong-type error");
		xport::release_handle<Counter>(h, &counter_type);
		check(Counter::alive == 0, "release destroys the owned object");
	}

	{
		xp_handle h = xport::new_value(Counter(8), &counter_type);
		std::unique_ptr<Counter> taken = xport::take_unique<Counter>(h, &counter_type);
		check(taken && taken->value == 8, "unique_ptr parameter takes the object");
		check(failure_of([&] { xport::pin<Counter>(h, &counter_type); }) == XP_ERR_NULL_DEREF,
		      "using a handle whose object was handed over is a null-deref error");
		xport::release_handle<Counter>(h, &counter_type);
		check(Counter::alive == 1, "releasing the emptied slot leaves the provider's object alone");
		taken.reset();
	}

	{
		xp_handle h = xport::new_owned(std::make_unique<Counter>(1), &counter_type);
		std::shared_ptr<Counter> provider_copy = xport::take_shared<Counter>(h, &counter_type);
		check(xport::pin<Counter>(h, &counter_type)->value == 1,
		      "an owned handle given out as shared still works");
		xport::release_handle<Counter>(h, &counter_type);
		check(Counter::alive == 1 && provider_copy->value == 1, "the provider's share keeps the object alive");
		xp_handle w = xport::new_weak(std::weak_ptr<Counter>(provider_copy), &counter_type);
		check(xport::pin<Counter>(w, &counter_type)->value == 1, "a weak handle reaches a live object");
		provider_copy.reset();
		check(failure_of([&] { xport::pin<Counter>(w, &counter_type); }) == XP_ERR_NULL_DEREF,
		      "a weak handle to a dead object is a null-deref error");
		xport::release_handle<Counter>(w, &counter_type);
	}

	{
		Counter c(4);
		xp_handle b = xport::new_borrowed(&c, &counter_type);
		check(xport::pin<Counter>(b, &counter_type)->value == 4, "a borrowed handle reaches the object");
		check(failure_of([&] { xport::take_shared<Counter>(b, &counter_type); }) == XP_ERR_INVALID_ARGUMENT &&
			  failure_of([&] { xport::take_unique<Counter>(b, &counter_type); }) == XP_ERR_INVALID_ARGUMENT,
		      "a borrowed handle cannot be shared or handed over");
		xport::release_handle<Counter>(b, &counter_type);
		check(c.value == 4, "releasing a borrowed handle leaves the object alone");
	}

	{
		check(xport::pin_nullable<Counter>(xp_handle{nullptr, nullptr}, &counter_type).ptr == nullptr,
		      "the consumer's NULL is a null handle");
		xp_handle null = xport::new_borrowed<Counter>(nullptr, &counter_type);
		check(null.ptr == nullptr && null.type == &counter_type, "a null pointer is a null handle");
		check(xport::pin_nullable<Counter>(null, &counter_type).ptr == nullptr,
		      "a nullable parameter accepts it");
		check(failure_of([&] { xport::pin<Counter>(null, &counter_type); }) == XP_ERR_NULL_DEREF,
		      "a non-nullable parameter does not");
		xport::release_handle<Counter>(null, &counter_type);
	}

	{
		xp_handle h = xport::new_value(MoveOnly(), &move_only_type);
		MoveOnly taken = xport::take_value<MoveOnly>(h, &move_only_type);
		check(*taken.p == 5, "a move-only class moves out");
		check(failure_of([&] { xport::take_value<MoveOnly>(h, &move_only_type); }) == XP_ERR_NULL_DEREF,
		      "and is gone from the handle");
		xport::release_handle<MoveOnly>(h, &move_only_type);
	}

	{
		struct Box {
			std::string text;
		};

		auto box = std::make_unique<Box>(Box{"hello"});
		const xp_str view = xport::to_str(box->text);
		xp_release release = xport::release_of(std::move(box));
		check(view.len == 5 && std::string(view.data, view.len) == "hello" && release.fn != nullptr, "a view");
		release.fn(release.ctx);
		check(xport::view_of(xp_str{nullptr, 0}).empty(), "an empty string may have a null pointer");
	}

	{
		xp_handle h = xport::new_owned(std::make_unique<Tally>(6), &tally_type);
		xport::Pin<Counter> base;
		check(xport::try_upcast<Counter, Tally>(h, &tally_type, true, false, base) && base->value == 6,
		      "a derived handle pins as its base");
		xport::release_handle<Tally>(h, &tally_type);
	}

	if (failures == 0) {
		std::printf("ok: xport handles\n");
	}

	return failures == 0 ? 0 : 1;
}
