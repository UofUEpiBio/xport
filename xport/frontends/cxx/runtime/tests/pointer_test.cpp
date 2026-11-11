#include <cstdio>
#include <memory>

#include "xport_cxx.hpp"

static int failures = 0;

static void check(bool ok, const char *what) {
    if (!ok) {
        std::fprintf(stderr, "FAILED: %s\n", what);
        failures++;
    }
}

template <class Body> static bool fails_with(xp_error_kind kind, Body body) {
    try {
        body();
    } catch (const xport::Failure &f) {
        return f.kind == kind;
    }

    return false;
}

struct Keeper {
    static inline int last_read = 0;
    const int *kept;
    explicit Keeper(const int *p) : kept(p) {}
    ~Keeper() { last_read = *kept; }
};

static const xp_type_info keeper_type = {"Keeper", 1, 0, nullptr};

static void extents() {
    xport::check_covers(3, 3);
    xport::check_covers(4, int32_t(3));
    xport::check_covers(0, uint8_t(0));
    check(fails_with(XP_ERR_INVALID_ARGUMENT, [] { xport::check_covers(2, 3); }),
          "a short buffer is refused");
    check(fails_with(XP_ERR_INVALID_ARGUMENT, [] { xport::check_covers(5, int32_t(-1)); }),
          "a negative extent is refused");
}

static void object_storage_outlives_the_object_that_reads_it() {
    xport::ResultStorage inputs;
    int *value = inputs.allocate<int>(1);
    *value = 7;
    xp_handle h = xport::new_owned(xport::construct<Keeper>(static_cast<const int *>(value)),
                       &keeper_type);
    xport::retain_in<Keeper>(h, std::move(inputs));
    Keeper::last_read = 0;
    xport::release_handle<Keeper>(h, &keeper_type);
    check(Keeper::last_read == 7, "the object read its pointer while destroyed, "
                      "before the storage was freed");
}

static void receiver_must_own_to_retain() {
    int local = 1;
    xp_handle borrowed = xport::new_borrowed(&local, &keeper_type);

    auto pin = xport::pin<int>(borrowed, &keeper_type);
    check(pin.retained == nullptr, "a borrowed receiver cannot hold retained storage");
    xport::release_handle<int>(borrowed, &keeper_type);
    xp_handle owned = xport::new_owned(std::make_unique<int>(2), &keeper_type);

    auto pinned = xport::pin<int>(owned, &keeper_type);
    check(pinned.retained != nullptr, "an owning receiver can");
    xport::release_handle<int>(owned, &keeper_type);
}

static void program_storage_is_never_freed_or_moved() {
    int *first = xport::program_storage().allocate<int>(1);
    *first = 11;
    for (int i = 0; i < 1000; i++) {
        *xport::program_storage().allocate<int>(16) = i;
    }

    check(*first == 11, "program storage is stable");
}

struct PointerCodec {
    static const int *decode_result(int32_t value, xport::ResultStorage &inputs, xport::ResultStorage &) {
        int *p = inputs.allocate<int>(1);
        *p = value;
        return p;
    }

    static int decode_arg(std::integral_constant<size_t, 0>, int32_t value, xport::ResultStorage &) {
        return value;
    }

    static void encode_result(const int *, int32_t &, xport::ResultStorage &, xport::ResultStorage &) {}

    static void encode_arg(std::integral_constant<size_t, 0>, int value, int32_t &out, xport::ResultStorage &) {
        out = value;
    }
};

using PointerAdaptor =
    xport::Callback<std::function<const int *(int)>, int32_t(int32_t), PointerCodec>;

static xp_status echo(void *, const void *const *args, xp_callback_sink sink, void *context,
              xp_error **error) {
    const int32_t reply = *static_cast<const int32_t *>(args[0]);
    return sink(context, &reply, error);
}

static void callable_holds_its_results() {
    const xp_callback input{echo, nullptr, nullptr, nullptr};
    auto function = PointerAdaptor::from_c(input);
    const int *a = function(1);
    const int *b = function(2);
    check(*a == 1 && *b == 2, "results of one callable stay valid together");
}

struct Thing {
    static inline int alive = 0;
    int value;
    explicit Thing(int v) : value(v) { alive++; }
    ~Thing() { alive--; }
};

struct Watcher {
    const Thing *watched;
    static inline int last_seen = 0;
    explicit Watcher(const Thing *t) : watched(t) {}
    ~Watcher() { last_seen = watched->value; } // reads it again when it dies
};

static const xp_type_info thing_type = {"Thing", 1, 0, nullptr};
static const xp_type_info watcher_type = {"Watcher", 1, 0, nullptr};

static void a_pinned_argument_outlives_its_handle() {
    xp_handle thing = xport::new_owned(std::make_unique<Thing>(9), &thing_type);
    auto argument = xport::pin<Thing>(thing, &thing_type);
    std::vector<xport::PinToken> tokens;
    tokens.push_back(argument.keep_alive());
    xp_handle watcher =
        xport::new_owned(xport::construct<Watcher>(argument.ptr), &watcher_type);
    xport::retain_pins_in<Watcher>(watcher, std::move(tokens));

    xport::release_handle<Thing>(thing, &thing_type);
    check(Thing::alive == 1, "a pinned argument is not destroyed when the "
                 "consumer releases its handle");
    check(xport::pin<Watcher>(watcher, &watcher_type).ptr->watched->value == 9,
          "and the receiver still reads it");
    Watcher::last_seen = 0;
    xport::release_handle<Watcher>(watcher, &watcher_type);
    check(Watcher::last_seen == 9, "the receiver read it while being destroyed");
    check(Thing::alive == 0, "the argument goes with the last receiver");
}

static void the_other_order_and_unpinned_handles_are_ordinary() {
    xp_handle thing = xport::new_owned(std::make_unique<Thing>(4), &thing_type);
    auto argument = xport::pin<Thing>(thing, &thing_type);
    std::vector<xport::PinToken> tokens;
    tokens.push_back(argument.keep_alive());

    xp_handle watcher =
        xport::new_owned(xport::construct<Watcher>(argument.ptr), &watcher_type);
    xport::retain_pins_in<Watcher>(watcher, std::move(tokens));
    xport::release_handle<Watcher>(watcher, &watcher_type);
    check(Thing::alive == 1, "releasing the receiver first leaves the argument to its handle");
    xport::release_handle<Thing>(thing, &thing_type);
    check(Thing::alive == 0, "which then releases it normally");
}

static void borrowed_and_null_handles() {
    Thing local(1);
    xp_handle borrowed = xport::new_borrowed(&local, &thing_type);
    check(fails_with(XP_ERR_INVALID_ARGUMENT,
             [] {
                 Thing t(2);
                 xp_handle h = xport::new_borrowed(&t, &thing_type);
                 xport::pin<Thing>(h, &thing_type).keep_alive();
             }),
          "a borrowed handle of unknown origin cannot be kept by another object");
    xport::release_handle<Thing>(borrowed, &thing_type);
    check(!xport::Pin<Thing>{}.keep_alive(), "a null handle keeps nothing alive");
}

static void pinned_forever() {
    xp_handle thing = xport::new_owned(std::make_unique<Thing>(5), &thing_type);
    std::vector<xport::PinToken> tokens;
    tokens.push_back(xport::pin<Thing>(thing, &thing_type).keep_alive());
    xport::retain_forever(std::move(tokens));
    xport::release_handle<Thing>(thing, &thing_type);
    check(Thing::alive == 1, "lifetime:program keeps the argument for the rest of the process");
}

struct Peer {
    static inline int alive = 0;
    Peer() { alive++; }
    ~Peer() { alive--; }
};

static const xp_type_info peer_type = {"Peer", 1, 0, nullptr};

static xp_handle peer() { return xport::new_owned(std::make_unique<Peer>(), &peer_type); }

static void keep(xp_handle holder, xp_handle held) {
    std::vector<xport::PinToken> tokens;
    tokens.push_back(xport::pin<Peer>(held, &peer_type).keep_alive());
    xport::retain_pins_in<Peer>(holder, std::move(tokens));
}

static void release(xp_handle h) { xport::release_handle<Peer>(h, &peer_type); }

static void pins_that_form_a_cycle_are_collected() {
    for (const bool a_first : {true, false}) {
        xp_handle a = peer(), b = peer();
        keep(a, b);
        keep(b, a);
        release(a_first ? a : b);
        check(Peer::alive == 2, "one released member of a cycle leaves both alive: "
                    "the other handle is still held");
        check(xport::pin<Peer>(a_first ? b : a, &peer_type).ptr != nullptr, "and usable");
        release(a_first ? b : a);
        check(Peer::alive == 0, "the cycle goes when its last handle does");
    }

    xp_handle a = peer(), b = peer(), c = peer();
    keep(a, b);
    keep(b, a);
    keep(c, a);
    release(a);
    release(b);
    check(Peer::alive == 3, "a cycle something outside still keeps is not collected");
    release(c);
    check(Peer::alive == 0, "and goes when that is released");

    xp_handle ring[5];
    for (auto &h : ring) {
        h = peer();
    }

    for (int i = 0; i < 5; i++) {
        keep(ring[i], ring[(i + 1) % 5]);
    }

    for (int i : {3, 0, 4, 1}) {
        release(ring[i]);
    }

    check(Peer::alive == 5, "a ring with one handle left is intact");
    release(ring[2]);
    check(Peer::alive == 0, "and collected when it is released");
}

static void an_object_that_keeps_things_is_not_handed_to_the_provider() {
    xp_handle a = peer(), b = peer();
    keep(a, b);
    check(fails_with(XP_ERR_INVALID_ARGUMENT,
             [&] { (void)xport::take_unique<Peer>(a, &peer_type); }),
          "an object that keeps another alive cannot be handed to the provider");
    xport::ResultStorage storage;
    xp_handle c = peer();

    xport::retain_in<Peer>(c, std::move(storage));
    xport::ResultStorage held;
    held.allocate<int>(1);

    xport::retain_in<Peer>(c, std::move(held));
    check(fails_with(XP_ERR_INVALID_ARGUMENT,
             [&] { (void)xport::take_unique<Peer>(c, &peer_type); }),
          "nor one that keeps storage");
    release(a);
    release(b);
    release(c);
    check(Peer::alive == 0, "and nothing leaked");
}

static void a_borrowed_handle_is_kept_through_its_owner() {
    struct Parent {
        Peer child;
    };

    static const xp_type_info parent_type = {"Parent", 1, 0, nullptr};
    xp_handle parent = xport::new_owned(std::make_unique<Parent>(), &parent_type);
    auto me = xport::pin<Parent>(parent, &parent_type, true,
                     true); // the child is borrowed from this

    xp_handle child = xport::new_borrowed(&me.ptr->child, &peer_type, me.source, true);
    xp_handle watcher = peer();
    keep(watcher, child);
    xport::release_handle<Peer>(child, &peer_type);
    xport::release_handle<Parent>(parent, &parent_type);
    check(Peer::alive == 2, "the owner of a kept borrowed object outlives its handle");
    release(watcher);
    check(Peer::alive == 0, "and goes with the receiver");

    xp_handle owner = xport::new_owned(std::make_unique<Parent>(), &parent_type);
    auto owner_pin = xport::pin<Parent>(owner, &parent_type, true, true);
    xp_handle borrowed_child =
        xport::new_borrowed(&owner_pin.ptr->child, &peer_type, owner_pin.source, true);
    auto receiver = xport::pin<Peer>(borrowed_child, &peer_type);

    check(receiver.retained != nullptr && receiver.pinned != nullptr,
          "a borrowed receiver can retain, in its owner");
    xport::release_handle<Peer>(borrowed_child, &peer_type);
    xport::release_handle<Parent>(owner, &parent_type);
    check(Peer::alive == 0, "and nothing leaked");
}

int main() {
    pins_that_form_a_cycle_are_collected();
    an_object_that_keeps_things_is_not_handed_to_the_provider();
    a_borrowed_handle_is_kept_through_its_owner();
    a_pinned_argument_outlives_its_handle();
    the_other_order_and_unpinned_handles_are_ordinary();
    borrowed_and_null_handles();
    pinned_forever();
    extents();
    object_storage_outlives_the_object_that_reads_it();
    receiver_must_own_to_retain();
    program_storage_is_never_freed_or_moved();
    callable_holds_its_results();
    return failures == 0 ? 0 : 1;
}
