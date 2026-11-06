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

struct MoveOnly {
    std::unique_ptr<int> p = std::make_unique<int>(5);
};

static const xp_type_info counter_type = {"Counter", 1, 0, nullptr};
static const xp_type_info gadget_type = {"Gadget", 2, 0, nullptr};
static const xp_type_info move_only_type = {"MoveOnly", 3, 0, nullptr};

template <class Body> static xp_status failure_of(Body &&body) {
    xp_error *err = nullptr;
    const xp_status status = xport::guard(&err, {}, body);
    xp_error_free(err);
    return status;
}

int main() {
    {
        xp_handle h = xport::new_owned(std::make_unique<Counter>(3), &counter_type);
        check(h.type == &counter_type && h.ptr != nullptr, "an owned handle");
        check(xport::pin<Counter>(h, &counter_type)->value == 3, "pin reaches the object");
        check(xport::take_value<Counter>(h, &counter_type).value == 3 &&
              Counter::alive == 2,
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
        check(failure_of([&] { xport::pin<Counter>(h, &counter_type); }) ==
              XP_ERR_NULL_DEREF,
              "using a handle whose object was handed over is a null-deref error");
        xport::release_handle<Counter>(h, &counter_type);
        check(Counter::alive == 1,
              "releasing the emptied slot leaves the provider's object alone");
        taken.reset();
    }

    {
        xp_handle h = xport::new_owned(std::make_unique<Counter>(1), &counter_type);
        std::shared_ptr<Counter> provider_copy =
            xport::take_shared<Counter>(h, &counter_type);
        check(xport::pin<Counter>(h, &counter_type)->value == 1,
              "an owned handle given out as shared still works");
        xport::release_handle<Counter>(h, &counter_type);
        check(Counter::alive == 1 && provider_copy->value == 1,
              "the provider's share keeps the object alive");
        xp_handle w = xport::new_weak(std::weak_ptr<Counter>(provider_copy), &counter_type);
        check(xport::pin<Counter>(w, &counter_type)->value == 1,
              "a weak handle reaches a live object");
        provider_copy.reset();
        check(failure_of([&] { xport::pin<Counter>(w, &counter_type); }) ==
              XP_ERR_NULL_DEREF,
              "a weak handle to a dead object is a null-deref error");
        xport::release_handle<Counter>(w, &counter_type);
    }

    {
        Counter c(4);
        xp_handle b = xport::new_borrowed(&c, &counter_type);
        check(xport::pin<Counter>(b, &counter_type)->value == 4,
              "a borrowed handle reaches the object");
        check(failure_of([&] { xport::take_shared<Counter>(b, &counter_type); }) ==
                  XP_ERR_INVALID_ARGUMENT &&
              failure_of([&] { xport::take_unique<Counter>(b, &counter_type); }) ==
                  XP_ERR_INVALID_ARGUMENT,
              "a borrowed handle cannot be shared or handed over");
        xport::release_handle<Counter>(b, &counter_type);
        check(c.value == 4, "releasing a borrowed handle leaves the object alone");
    }

    {
        check(
            xport::pin_nullable<Counter>(xp_handle{nullptr, nullptr}, &counter_type).ptr ==
            nullptr,
            "the consumer's NULL is a null handle");
        xp_handle null = xport::new_borrowed<Counter>(nullptr, &counter_type);
        check(null.ptr == nullptr && null.type == &counter_type,
              "a null pointer is a null handle");
        check(xport::pin_nullable<Counter>(null, &counter_type).ptr == nullptr,
              "a nullable parameter accepts it");
        check(failure_of([&] { xport::pin<Counter>(null, &counter_type); }) ==
              XP_ERR_NULL_DEREF,
              "a non-nullable parameter does not");
        xport::release_handle<Counter>(null, &counter_type);
    }

    {
        xp_handle h = xport::new_value(MoveOnly(), &move_only_type);
        MoveOnly taken = xport::take_value<MoveOnly>(h, &move_only_type);
        check(*taken.p == 5, "a move-only class moves out");
        check(failure_of([&] { xport::take_value<MoveOnly>(h, &move_only_type); }) ==
              XP_ERR_NULL_DEREF,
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
        check(view.len == 5 && std::string(view.data, view.len) == "hello" &&
              release.fn != nullptr,
              "a view");
        release.fn(release.ctx);
        check(xport::view_of(xp_str{nullptr, 0}).empty(),
              "an empty string may have a null pointer");
    }

    if (failures == 0) {
        std::printf("ok: xport handles\n");
    }

    return failures == 0 ? 0 : 1;
}
