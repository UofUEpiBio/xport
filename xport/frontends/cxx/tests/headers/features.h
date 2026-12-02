#pragma once
#include <memory>
#include <optional>
#include <stdexcept>
#include <string>
#include <string_view>
#include <tuple>
#include <variant>
namespace f
{
    enum class Color { Red, Blue = 5 };
    struct Point {
        double x;
        double y;
    };
    struct Tagged {
        std::string tag;
        std::optional<int> rank;
        Color color;
        Point at;
    };
    class Problem : public std::runtime_error
    {
    public:
        using std::runtime_error::runtime_error;
    };
    std::string shout(std::string_view s);
    Color next(Color c);
    Point mid(Point a, const Point &b);
    Tagged retag(Tagged t);
    std::optional<double> half(std::optional<double> v);
    std::variant<int, std::string> pick(bool number);
    std::pair<int, std::string> split(const std::string &s);
    std::tuple<int, double> two();
    void fail(int level)
    {
        if (level > 0)
            throw Problem("too high");
        throw std::logic_error("no");
    }
    class Counter
    {
    public:
        int count = 0;
        std::string label;
        explicit Counter(int start)
            : count(start)
        {
        }
        int add(int n);
        Counter &self();
        const std::string &name() const;
        static int zero();
    };
    std::unique_ptr<Counter> make(int start);
}
