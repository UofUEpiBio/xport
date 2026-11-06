#include <cstdio>
#include <stdexcept>
#include <string>

#include "xport_cxx.hpp"

namespace lib {
struct Problem : std::runtime_error {
    using std::runtime_error::runtime_error;
};

struct SpecificProblem : Problem {
    using Problem::Problem;
};

struct Plain {}; // not a std::exception (on purpose!)
} // namespace lib

static int failures = 0;

static void check(bool ok, const char *what) {
    if (!ok) {
        std::fprintf(stderr, "FAILED: %s\n", what);
        failures++;
    }
}

using xport::NameSource;

template <NameSource Mode, class Throw>
static std::string name_of(Throw thrown, std::string *message = nullptr) {
    xp_error *err = nullptr;
    const xp_status status = xport::guard<Mode, lib::Problem, lib::Plain>(
        &err, {"lib::Problem", "lib::Plain"}, [&] { throw thrown; });
    check(status == XP_ERR_EXCEPTION && err != nullptr && err->kind == XP_ERR_EXCEPTION,
          "an exception is an error");
    std::string out = err != nullptr ? err->type_name : "";
    if (message != nullptr && err != nullptr) {
        *message = err->message;
    }

    xp_error_free(err);
    return out;
}

int main() {
    xp_error *err = reinterpret_cast<xp_error *>(1); // garbage: guard must reset it
    int result = 0;
    check(xport::guard(&err, {}, [&] { result = 7; }) == XP_OK && err == nullptr && result == 7,
          "a normal call");

    std::string message;
    check(name_of<NameSource::Hardcoded>(lib::Problem("boom"), &message) == "lib::Problem" &&
          message == "boom",
          "hardcoded: a listed type has its listed name, and its message");
    check(name_of<NameSource::Hardcoded>(lib::SpecificProblem("x")) == "lib::Problem",
          "hardcoded: a type derived from a listed one matches that clause");
    check(name_of<NameSource::Hardcoded>(std::runtime_error("x")) == "std::exception",
          "hardcoded: another std exception is std::exception");
    check(name_of<NameSource::PreferHardcoded>(lib::Problem("x")) == "lib::Problem",
          "prefer-hardcoded: a listed type keeps its listed name");
    check(name_of<NameSource::Hardcoded>(lib::Plain{}, &message) == "" &&
          message == "unknown exception",
          "non-std exceptions remain unknown even if listed");
    check(name_of<NameSource::Hardcoded>(42, &message) == "" && message == "unknown exception",
          "anything else is an unknown exception");

#ifdef XPORT_HAVE_RTTI
    check(name_of<NameSource::PreferHardcoded>(std::runtime_error("x")) ==
          "std::runtime_error (via rtti)",
          "prefer-hardcoded: the RTTI name when only std::exception matched");
    check(name_of<NameSource::PreferHardcoded>(std::exception()) == "std::exception",
          "prefer-hardcoded: no mark when RTTI agrees with the generic name");
    check(name_of<NameSource::PreferRtti>(lib::SpecificProblem("x")) ==
          "lib::SpecificProblem (via rtti)",
          "prefer-rtti: the dynamic type, even where a listed clause matched");
    check(name_of<NameSource::Rtti>(lib::Problem("x")) == "lib::Problem (via rtti)",
          "rtti: always RTTI");
    check(name_of<NameSource::PreferRtti>(std::exception()) == "std::exception (via rtti)",
          "prefer-rtti marks an exact std::exception too");
#else
    check(name_of<NameSource::PreferHardcoded>(std::runtime_error("x")) == "std::exception",
          "prefer-hardcoded without RTTI is hardcoded");
    check(name_of<NameSource::PreferRtti>(lib::SpecificProblem("x")) == "lib::Problem",
          "prefer-rtti without RTTI is hardcoded");
#endif

    xp_error *failure = nullptr;
    check(xport::guard(&failure, {}, [] { throw xport::Failure{XP_ERR_WRONG_TYPE, "nope"}; }) ==
              XP_ERR_WRONG_TYPE &&
          failure != nullptr && failure->kind == XP_ERR_WRONG_TYPE &&
          std::string(failure->message) == "nope",
          "a runtime Failure keeps its kind and message");
    xp_error_free(failure);

    if (failures == 0) {
        std::printf("ok: xport guard\n");
    }

    return failures == 0 ? 0 : 1;
}
