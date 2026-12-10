#ifndef XPORT_TESTS_CHECK_HPP
#define XPORT_TESTS_CHECK_HPP

#include <doctest/doctest.h>

#define CHECK_FOR(what, ...)                                                                                           \
	do {                                                                                                           \
		INFO((what));                                                                                          \
		CHECK((__VA_ARGS__));                                                                                  \
	} while (false)

#endif
