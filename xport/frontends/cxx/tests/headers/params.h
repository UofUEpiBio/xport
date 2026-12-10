#pragma once
#include <stdexcept>
namespace d {
class Thing {
public:
	int value() const { return 1; }
};

inline void fill_first(int &x) { x = 1; }
void fill(int &x);
int read(const int &x);
void take(Thing *t);
void take_ref(Thing &t);
inline void fail() { throw std::runtime_error("no"); }
} // namespace d
