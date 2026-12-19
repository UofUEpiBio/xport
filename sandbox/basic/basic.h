#pragma once

#include <xport.h>

#include <array>
#include <deque>
#include <functional>
#include <list>
#include <map>
#include <optional>
#include <span>
#include <stdexcept>
#include <string>
#include <utility>
#include <variant>
#include <vector>

namespace basic {
inline double
add(double a, double b)
{
	return a + b;
}

inline int
count()
{
	return 42;
}

inline void
fail()
{
	throw std::runtime_error("boom");
}

inline bool
flip(bool b)
{
	return !b;
}

inline int
scale(int x)
{
	return 2 * x;
}

inline std::string
kind(int)
{
	return "int";
}

inline std::string
kind(double)
{
	return "double";
}

inline std::string
kind(const std::string &)
{
	return "string";
}

inline int
apply_twice(const std::function<int(int)> &f, int x)
{
	return f(f(x));
}

inline std::string
join_labels(const std::function<std::string(const std::string &)> &decorate, std::vector<std::string> labels)
{
	std::string joined;
	for (const std::string &label : labels) {
		joined += decorate(label);
	}

	return joined;
}

inline int
adjust(const std::function<void(int &)> &update, int x)
{
	update(x);
	return x;
}

// xport: min.n=1
// xport: max.n=9
// xport: max.return=100
inline int
tens(int n)
{
	return n * 20;
}

inline std::vector<double>
cumulative_totals(std::vector<double> values)
{
	double total = 0;
	for (double &value : values) {
		total += value;
		value = total;
	}

	return values;
}

inline std::array<int, 2>
ordered_limits(std::array<int, 2> limits)
{
	if (limits[1] < limits[0]) {
		std::swap(limits[0], limits[1]);
	}

	return limits;
}

inline void
apply_offset(std::span<double> values, double offset)
{
	for (double &value : values) {
		value += offset;
	}
}

inline std::vector<std::vector<int>>
double_rows(std::vector<std::vector<int>> rows)
{
	for (auto &row : rows) {
		for (int &value : row) {
			value *= 2;
		}
	}

	return rows;
}

inline std::map<std::string, int>
label_counts(const std::list<std::string> &labels)
{
	std::map<std::string, int> counts;
	for (const auto &label : labels) {
		++counts[label];
	}

	return counts;
}

inline void
record_latest(std::deque<int> &recent, int value)
{
	recent.push_back(value);
	if (recent.size() > 3) {
		recent.pop_front();
	}
}

class Samples {
	std::vector<double> values_;

    public:
	explicit Samples(std::vector<double> values)
	    : values_(std::move(values))
	{
	}

	void append(double value) { values_.push_back(value); }
	std::span<const double> values() const { return values_; }
};

enum class Mode { Manual, Automatic };

struct XPORT_ANNO("xport:representation=value") Reading {
	std::string label;
	int value;
	Mode mode;

	int current() const { return value; }
};

inline std::pair<std::string, int>
describe(const Reading &reading)
{
	return { reading.label, reading.value };
}

inline std::string
format(std::variant<int, std::string> value)
{
	if (const int *number = std::get_if<int>(&value)) {
		return std::to_string(*number);
	}

	return std::get<std::string>(std::move(value));
}

inline void
increment(int *value)
{
	if (value != nullptr) {
		++*value;
	}
}

class Counter {
    public:
	int value;
	std::string label;

	Counter(int start, std::string name)
	    : value(start)
	    , label(std::move(name))
	{
	}

	int change(std::optional<int> step) { return value += step.value_or(1); }
	Reading snapshot() const { return { label, value, Mode::Manual }; }
	const Counter &view() const { return *this; }
};

inline Counter
counter_from_reading(const Reading &reading)
{
	if (reading.mode != Mode::Manual) {
		throw std::invalid_argument("only manual counters can be restored");
	}

	return Counter(reading.current(), reading.label);
}
} // namespace basic
