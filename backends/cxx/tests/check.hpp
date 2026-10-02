#ifndef XPORT_TESTS_CHECK_HPP
#define XPORT_TESTS_CHECK_HPP

#include <cstdio>
#include <string>

inline int failures = 0;

inline void check(bool ok, const char *what) {
    if (!ok) {
        std::fprintf(stderr, "FAILED: %s\n", what);
        failures++;
    }
}

inline void check(bool ok, const std::string &what) { check(ok, what.c_str()); }

void contract_property_checks();

#endif
