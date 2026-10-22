/* clang-format Language: C */

#ifndef XPORT_ABI_H
#define XPORT_ABI_H

#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#ifdef __cplusplus
extern "C" {
#endif

#define XPORT_ABI_VERSION 0

typedef enum xp_error_kind {
    XP_OK = 0,
    XP_ERR_EXCEPTION = 1, /* the provider threw */
    XP_ERR_INVALID_ARGUMENT = 2,
    XP_ERR_NULL_DEREF = 3,
    XP_ERR_WRONG_TYPE = 4, /* a handle of the wrong class */
    XP_ERR_UNSUPPORTED = 5
} xp_error_kind;

typedef int32_t xp_status;

typedef struct xp_error {
    xp_error_kind kind;
    char *message;
    char *type_name; /* owned: provider exception type, or "" */
} xp_error;

static inline char *
xp_dup_cstr(const char *s)
{
    size_t n = strlen(s) + 1;
    char *p = (char *)malloc(n);
    if (p != NULL) {
        memcpy(p, s, n);
    }

    return p;
}

static inline xp_error *
xp_error_new(xp_error_kind kind, const char *message, const char *type_name)
{
    xp_error *e = (xp_error *)malloc(sizeof(*e));
    if (e == NULL) {
        return NULL;
    }

    e->kind = kind;
    e->message = xp_dup_cstr(message != NULL ? message : "");
    e->type_name = xp_dup_cstr(type_name != NULL ? type_name : "");
    return e;
}

static inline void
xp_error_free(xp_error *e)
{
    if (e != NULL) {
        free(e->message);
        free(e->type_name);
        free(e);
    }
}

typedef struct xp_release {
    void (*fn)(void *ctx);
    void *ctx;
} xp_release;


typedef enum xp_dtype {
    XP_BOOL = 1, /* uint8_t */
    XP_I8,
    XP_I16,
    XP_I32,
    XP_I64,
    XP_U8,
    XP_U16,
    XP_U32,
    XP_U64,
    XP_F32,
    XP_F64,
    XP_RECORD /* element C type is specified by the GAD spec */
} xp_dtype;

typedef struct xp_str {
    const char *data;
    size_t len;
} xp_str;

typedef struct xp_type_info {
    const char *name;
    uint32_t id;
    uint32_t n_bases;
    const uint32_t *bases; /* ids of direct bases */
} xp_type_info;

typedef struct xp_handle {
    void *ptr;
    const xp_type_info *type;
} xp_handle;

enum {
    XP_ARRAY_READONLY = 1u << 0,
    XP_ARRAY_CONTIGUOUS = 1u << 1,
    XP_ARRAY_FORTRAN = 1u << 2,
};

typedef struct xp_array {
    void *data;
    xp_dtype dtype;
    size_t rank;
    const size_t *shape;
    const ptrdiff_t *strides;
    size_t offset;
    size_t align;
    size_t capacity;
    uint32_t flags;
    xp_release owner;
} xp_array;

static inline int
xp_array_index(const xp_array *array, size_t logical, size_t *out)
{
    if (array->rank == 0 || array->shape == NULL || array->strides == NULL) {
        return 0;
    }

    size_t positive = array->offset;
    size_t negative = 0;
    for (size_t axis = array->rank; axis > 0; --axis) {
        const size_t extent = array->shape[axis - 1];
        const ptrdiff_t stride = array->strides[axis - 1];
        if (extent == 0) {
            return 0;
        }

        const size_t coordinate = logical % extent;
        logical /= extent;
        const size_t magnitude = stride < 0 ? (size_t)(-(stride + 1)) + 1 : (size_t)stride;
        size_t *total = stride < 0 ? &negative : &positive;
        if (coordinate != 0 && magnitude > (SIZE_MAX - *total) / coordinate) {
            return 0;
        }

        *total += coordinate * magnitude;
    }

    if (logical != 0 || negative > positive || positive - negative >= array->capacity) {
        return 0;
    }

    *out = positive - negative;
    return 1;
}

static inline const void *
xp_array_dense_data(const xp_array *array, size_t width)
{
    if (width == 0 || array->rank != 1 || array->shape == NULL || array->strides == NULL ||
        array->shape[0] == 0 || array->strides[0] != 1 || array->data == NULL ||
        array->offset >= array->capacity || array->shape[0] > array->capacity - array->offset ||
        array->capacity > SIZE_MAX / width) {
        return NULL;
    }

    return (const unsigned char *)array->data + array->offset * width;
}

static inline uint32_t
xp_array_layout_flags(const xp_array *array)
{
    if (array->rank == 0 || array->shape == NULL || array->strides == NULL) {
        return 0;
    }

    for (size_t axis = 0; axis < array->rank; ++axis) {
        if (array->shape[axis] == 0) {
            return XP_ARRAY_CONTIGUOUS | XP_ARRAY_FORTRAN;
        }
    }

    uint32_t flags = 0;
    for (int fortran = 0; fortran <= 1; ++fortran) {
        size_t stride = 1;
        int dense = 1;
        for (size_t i = 0; i < array->rank; ++i) {
            const size_t axis = fortran ? i : array->rank - i - 1;
            const size_t extent = array->shape[axis];
            if (extent == 1) {
                continue;
            }

            if (array->strides[axis] < 0 || (size_t)array->strides[axis] != stride ||
                extent > SIZE_MAX / stride) {
                dense = 0;
                break;
            }

            stride *= extent;
        }

        if (dense) {
            flags |= XP_ARRAY_CONTIGUOUS;

            if (fortran) {
                flags |= XP_ARRAY_FORTRAN;
            }
        }
    }

    return flags;
}

typedef struct xp_accessor {
    void *ctx;
    xp_status (*size)(void *ctx, size_t *out, xp_error **err);
    xp_status (*get)(void *ctx, size_t index, void *out, xp_error **err);
    xp_status (*set)(void *ctx, size_t index, const void *value, xp_error **err); /* optional */
    xp_status (*iterate)(void *ctx, xp_status (*visit)(void *user, const void *elem),
        void *user, /* optional */
        xp_error **err);
    xp_release release;
} xp_accessor;

typedef struct xp_callback_handle {
    xp_handle value;
    uint8_t writable;
    xp_status (*retain)(xp_handle value, xp_handle *out, xp_error **err);
} xp_callback_handle;

typedef struct xp_callback_borrowed {
    xp_callback_handle handle;
    size_t parent;
} xp_callback_borrowed;

typedef xp_callback_handle xp_value_handle;

typedef struct xp_callback_inout {
    const void *value;
    void *context;
    xp_status (*write)(void *context, const void *updated, xp_error **err);
} xp_callback_inout;

typedef xp_status (*xp_callback_sink)(void *context, const void *value, xp_error **error);
typedef xp_status (*xp_callback_fn)(void *userdata, const void *const *args, xp_callback_sink sink,
    void *context, xp_error **error);
typedef struct xp_callback {
    xp_callback_fn fn;
    void *userdata;
    void (*retain)(void *userdata);
    void (*release)(void *userdata);
} xp_callback;

#ifdef __cplusplus
}
#endif

#endif
