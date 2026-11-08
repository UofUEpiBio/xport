#include "xport_cxx.hpp"

#include <cassert>
#include <stdexcept>

struct Codec {
    static long decode_result(int64_t value, xport::ResultStorage &, xport::ResultStorage &) {
        return value;
    }

    static int decode_arg(std::integral_constant<size_t, 0>, int32_t value, xport::ResultStorage &) {
        return value;
    }

    static void encode_result(long value, int64_t &out, xport::ResultStorage &, xport::ResultStorage &) {
        out = value;
    }

    static void encode_arg(std::integral_constant<size_t, 0>, int value, int32_t &out, xport::ResultStorage &) {
        out = value;
    }
};
using Adaptor = xport::Callback<std::function<long(int)>, int64_t(int32_t), Codec>;

static xp_status receive(void *context, const void *value, xp_error **) {
    *static_cast<int64_t *>(context) = *static_cast<const int64_t *>(value);
    return XP_OK;
}

struct Consumer {
    int references = 0;
};

static xp_status consumer_call(void *data, const void *const *args, xp_callback_sink sink,
                   void *context, xp_error **error) {
    auto *consumer = static_cast<Consumer *>(data);
    assert(consumer->references > 0);
    const auto input = *static_cast<const int32_t *>(args[0]);
    if (input < 0) {
        *error = xp_error_new(XP_ERR_INVALID_ARGUMENT, "negative callback argument", "");
        return XP_ERR_INVALID_ARGUMENT;
    }

    const int64_t result = input + int64_t(2);
    return sink(context, &result, error);
}

int main() {
    Consumer consumer;
    const xp_callback input{consumer_call, &consumer,
                [](void *data) { ++static_cast<Consumer *>(data)->references; },
                [](void *data) { --static_cast<Consumer *>(data)->references; }};
    xp_callback returned = Adaptor::to_c(Adaptor::from_c(input));
    assert(consumer.references == 1);
    returned.retain(returned.userdata);
    returned.release(returned.userdata);

    int32_t argument = 3;
    int64_t result = 0;
    xp_error *error = nullptr;
    const void *args[] = {&argument};

    assert(returned.fn(returned.userdata, args, receive, &result, &error) == XP_OK);
    assert(result == 5 && error == nullptr);
    argument = -1;
    assert(returned.fn(returned.userdata, args, receive, &result, &error) == XP_ERR_INVALID_ARGUMENT);
    assert(error && std::string(error->message) == "negative callback argument");
    xp_error_free(error);
    returned.release(returned.userdata);
    assert(consumer.references == 0);

    bool unwound = false;
    struct Scope {
        bool &unwound;
        ~Scope() { unwound = true; }
    };

    const xp_status status = xport::guard(&error, {}, [&] {
        Scope scope{unwound};
        Adaptor::from_c(input)(-1);
    });

    assert(status == XP_ERR_INVALID_ARGUMENT && unwound && consumer.references == 0);
    xp_error_free(error);
}
