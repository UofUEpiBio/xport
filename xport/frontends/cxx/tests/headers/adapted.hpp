#pragma once

#include <xport.h>

#include <array>
#include <deque>
#include <functional>
#include <list>
#include <memory>
#include <set>
#include <string>
#include <utility>
#include <vector>

namespace ext {

template <class T> struct Small {
	std::vector<T> items;
};

struct BigInt {
	std::string digits;
};

struct Maybe {
	bool has;
	double value;
};

struct Point {
	int x, y;
};

struct Either {
	std::variant<int, std::string> value;
};

struct Slice {
	double *first;
	std::size_t count;
};

// A shared pointer of the library's own, with no way to adopt a std::shared_ptr.
template <class T> struct Handle {
	std::shared_ptr<T> inner;
};

// A callable of its own. It owns a std::function here; the frontend only sees the adapter.
template <class Signature> struct Action;
template <class Result, class... Args> struct Action<Result(Args...)> {
	std::function<Result(Args...)> inner;
	Result operator()(Args... args) const { return inner(args...); }
};
template <class Result, class... Args> struct Action<Result(Args...) const> : Action<Result(Args...)> {};

// A callable that owns nothing: it points at one for the length of a call.
template <class Signature> struct Ref;
template <class Result, class... Args> struct Ref<Result(Args...)> {
	void *target = nullptr;
	Result (*call)(void *, Args...) = nullptr;
	Result operator()(Args... args) const { return call(target, args...); }
};

// A comparator with no state, so the set can be rebuilt from its items.
struct Descending {
	bool operator()(int a, int b) const { return a > b; }
};

} // namespace ext

namespace xport {

template <class T> struct adapt<ext::Small<T>> {
	using shape = shapes::sequence<T>;
	static std::size_t size(const ext::Small<T> &small) { return small.items.size(); }
	template <class Sink> static void read(const ext::Small<T> &small, Sink &&sink) {
		for (const auto &item : small.items) {
			sink(item);
		}
	}

	template <class Source> static ext::Small<T> build(std::size_t size, Source &&next) {
		ext::Small<T> small;
		for (std::size_t i = 0; i < size; i++) {
			small.items.push_back(next());
		}

		return small;
	}

	// Contiguous, so it takes the bulk paths.
	template <class V = ext::Small<T>> static const T *data(const V &small) { return small.items.data(); }
	static ext::Small<T> copy(const T *first, std::size_t size) { return {std::vector<T>(first, first + size)}; }
};

template <> struct adapt<ext::BigInt> {
	using shape = xport::shapes::text;
	static std::string read(const ext::BigInt &big) { return big.digits; }
	static ext::BigInt build(std::string_view digits) { return {std::string(digits)}; }
};

template <> struct adapt<ext::Maybe> {
	using shape = xport::shapes::optional<double>;
	static bool has(const ext::Maybe &maybe) { return maybe.has; }
	static const double &get(const ext::Maybe &maybe) { return maybe.value; }
	static ext::Maybe none() { return {false, 0}; }
	static ext::Maybe some(double value) { return {true, value}; }
};

template <> struct adapt<ext::Point> {
	using shape = xport::shapes::tuple<int, int>;
	template <std::size_t I> static const int &get(const ext::Point &point) { return I == 0 ? point.x : point.y; }
	static ext::Point build(int x, int y) { return {x, y}; }
};

template <> struct adapt<ext::Either> {
	using shape = xport::shapes::variant<int, std::string>;
	static std::size_t index(const ext::Either &either) { return either.value.index(); }
	template <std::size_t I> static const auto &get(const ext::Either &either) { return std::get<I>(either.value); }
	template <std::size_t I, class T> static ext::Either build(T item) {
		return {std::variant<int, std::string>(std::in_place_index<I>, std::move(item))};
	}
};

template <> struct adapt<ext::Slice> {
	using shape = xport::shapes::view<double>;
	static double *data(const ext::Slice &slice) { return slice.first; }
	static std::size_t size(const ext::Slice &slice) { return slice.count; }
	static ext::Slice over(double *first, std::size_t count) { return {first, count}; }
};

template <class T> struct adapt<ext::Handle<T>> {
	using shape = xport::shapes::shared<T>;
	static T *get(const ext::Handle<T> &handle) { return handle.inner.get(); }
};

template <class Signature> struct adapt<ext::Action<Signature>> {
	using shape = xport::shapes::function<Signature>;
	static bool empty(const ext::Action<Signature> &action) { return !action.inner; }
	template <class F> static ext::Action<Signature> build(F callable) {
		ext::Action<Signature> action;
		action.inner = callable;
		return action;
	}
};

template <class Result, class... Args> struct adapt<ext::Ref<Result(Args...)>> {
	using shape = xport::shapes::function_view<Result(Args...)>;
	template <class F> static ext::Ref<Result(Args...)> over(F &callable) {
		return {&callable,
			[](void *target, Args... args) -> Result { return (*static_cast<F *>(target))(args...); }};
	}
};

} // namespace xport

namespace lib {

void grow(ext::Small<double> &values);
std::vector<ext::BigInt> digits(const ext::Small<ext::BigInt> &values);
void visit(std::function<ext::BigInt(const ext::Small<int> &)> visitor);
ext::Maybe maybe(ext::Maybe value);
ext::Point point(const ext::Point &value);
ext::Either either(const ext::Either &value);
void scale(ext::Slice values);
std::set<int, ext::Descending> sorted(const std::set<int, ext::Descending> &values);
std::deque<std::array<int, 3>> rows(const std::list<std::string> &names);

class Widget {
public:
	explicit Widget(int value) : value_(value) {}
	int value() const { return value_; }

private:
	int value_;
};

// A virtual method's const belongs to the method, not to the callback that overrides it.
struct Figure {
	virtual ~Figure() = default;
	virtual int sides() const { return 0; }
};

ext::Handle<Widget> widget(int value);
int weigh(ext::Handle<Widget> widget);
std::vector<ext::Handle<Widget>> widgets(const std::vector<ext::Handle<Widget>> &given);
ext::Action<int(int)> twice(ext::Action<int(int)> action);
int visit_each(ext::Ref<int(int)> visitor);
int fixed(ext::Action<int(int) const> action);

} // namespace lib
