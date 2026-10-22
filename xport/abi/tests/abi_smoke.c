#include <stdio.h>
#include <string.h>

#include "xport_abi.h"

static uint32_t random_state = 149;

static uint32_t
sample(void)
{
    random_state ^= random_state << 13;
    random_state ^= random_state >> 17;
    random_state ^= random_state << 5;

    return random_state;
}

static int
check_dense_buffer(void)
{
    const int32_t data[] = { 1, 2, 3, 4 };
    size_t extent = 3;
    ptrdiff_t stride = 1;
    xp_array array = { (void *)data, XP_I32, 1, &extent, &stride, 1, 1, 4, 0, { NULL, NULL } };
    if (xp_array_dense_data(&array, sizeof(*data)) != data + 1) {
        return 0;
    }

    extent = 4;
    if (xp_array_dense_data(&array, sizeof(*data)) != NULL) {
        return 0;
    }

    extent = 3;
    stride = -1;
    array.flags = XP_ARRAY_CONTIGUOUS;

    return xp_array_dense_data(&array, sizeof(*data)) == NULL;
}

static int
check_arrays(void)
{
    size_t shape[2] = { 3, 4 };
    ptrdiff_t strides[2] = { 4, 1 };
    xp_array array = { NULL, XP_I32, 2, shape, strides, 0, 1, 12, 0, { NULL, NULL } };
    if (xp_array_layout_flags(&array) != XP_ARRAY_CONTIGUOUS) {
        return 0;
    }

    strides[0] = 1;
    strides[1] = 3;
    if (xp_array_layout_flags(&array) != (XP_ARRAY_CONTIGUOUS | XP_ARRAY_FORTRAN)) {
        return 0;
    }

    strides[1] = -3;
    if (xp_array_layout_flags(&array) != 0) {
        return 0;
    }

    shape[1] = 0;
    if (xp_array_layout_flags(&array) != (XP_ARRAY_CONTIGUOUS | XP_ARRAY_FORTRAN)) {
        return 0;
    }

    size_t actual;
    if (xp_array_index(&array, 0, &actual)) {
        return 0;
    }

    for (int trial = 0; trial < 200; ++trial) {
        shape[0] = 1 + sample() % 8;
        shape[1] = 1 + sample() % 8;
        strides[0] = (ptrdiff_t)(sample() % 19) - 9;
        strides[1] = (ptrdiff_t)(sample() % 19) - 9;
        array.offset = sample() % 100;
        array.capacity = 1 + sample() % 120;
        for (size_t row = 0; row < shape[0]; ++row) {
            for (size_t col = 0; col < shape[1]; ++col) {
                const ptrdiff_t expected = (ptrdiff_t)array.offset + (ptrdiff_t)row * strides[0] + (ptrdiff_t)col * strides[1];
                const int valid = expected >= 0 && (size_t)expected < array.capacity;

                if (xp_array_index(&array, row * shape[1] + col, &actual) != valid || (valid && actual != (size_t)expected)) {
                    return 0;
                }
            }
        }

        if (xp_array_index(&array, shape[0] * shape[1], &actual)) {
            return 0;
        }
    }

    return 1;
}

int
main(void)
{
    if (!check_arrays() || !check_dense_buffer()) {
        fprintf(stderr, "unexpected array layout\n");
        return 1;
    }

    xp_error *e = xp_error_new(XP_ERR_EXCEPTION, "boom", "std::runtime_error");
    if (e == NULL || e->kind != XP_ERR_EXCEPTION || strcmp(e->message, "boom") != 0 ||
        strcmp(e->type_name, "std::runtime_error") != 0) {
        fprintf(stderr, "xp_error_new broken\n");
        return 1;
    }

    xp_error_free(e);
    xp_error_free(NULL);

    e = xp_error_new(XP_ERR_UNSUPPORTED, NULL, NULL);
    if (e == NULL || e->message[0] != '\0' || e->type_name[0] != '\0') {
        fprintf(stderr, "null message must become empty\n");
        return 1;
    }

    xp_error_free(e);

    if (sizeof(xp_status) != 4 || sizeof(xp_str) != 2 * sizeof(void *)) {
        fprintf(stderr, "unexpected layout\n");
        return 1;
    }

    return 0;
}
