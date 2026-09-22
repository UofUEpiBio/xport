/*
 * xport_abi.h: the calling convention between provider shims and consumer glue (docs/ABI.md).
 * Hand-written C99. This file is the single source of truth for the ABI; the generated
 * layer-2 C header and every frontend include it and add nothing to these definitions.
 * DRAFT: scalars, strings, errors are settled for Phase 2. Handles, arrays, accessors and
 * callbacks are declared here so the shape is fixed, and are finalised in Phases 3, 4 and 6.
 */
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

/* ---- status and errors ---------------------------------------------------------------- */

typedef enum xp_error_kind {
	XP_OK = 0,
	XP_ERR_EXCEPTION = 1, /* the provider threw */
	XP_ERR_INVALID_ARGUMENT = 2,
	XP_ERR_NULL_DEREF = 3,
	XP_ERR_WRONG_TYPE = 4, /* a handle of the wrong class */
	XP_ERR_UNSUPPORTED = 5
} xp_error_kind;

/* Every shim function returns xp_status: XP_OK, or the xp_error_kind of the failure. */
typedef int32_t xp_status;

/* Heap-allocated. NULL on success. Released with xp_error_free. No thread-local state. */
typedef struct xp_error {
	xp_error_kind kind;
	char *message;	 /* owned, NUL-terminated, UTF-8 */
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

/* Never fails visibly: on allocation failure the fields degrade to NULL but the error is still returned. */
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

/* ---- ownership hook --------------------------------------------------------------------- */

/* Releases something the shim handed over. fn == NULL means nothing to release. */
typedef struct xp_release {
	void (*fn)(void *ctx);
	void *ctx;
} xp_release;

/* ---- scalars ---------------------------------------------------------------------------- */

/* Scalars cross by value. bool is uint8_t (0 or 1); size_t and 64-bit ints are fixed-width. */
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
	XP_F64
} xp_dtype;

/* ---- strings ---------------------------------------------------------------------------- */

/* UTF-8 by default. Not NUL-terminated: length is explicit. */
typedef struct xp_str {
	const char *data;
	size_t len;
} xp_str;

/* An owned string result: the consumer copies, then calls release. */
typedef struct xp_owned_str {
	xp_str str;
	xp_release release;
} xp_owned_str;

/* ---- handles (Phase 3) ------------------------------------------------------------------ */

typedef struct xp_type_info {
	const char *name;
	uint32_t id;
	uint32_t n_bases;
	const uint32_t *bases; /* ids of direct bases */
} xp_type_info;

/* The shim checks `type` before touching `ptr`: a wrong-class handle is XP_ERR_WRONG_TYPE, never a crash. */
typedef struct xp_handle {
	void *ptr;
	const xp_type_info *type;
} xp_handle;

/* ---- collections (Phase 4) -------------------------------------------------------------- */

enum { XP_ARRAY_READONLY = 1u << 0, XP_ARRAY_CONTIGUOUS = 1u << 1, XP_ARRAY_FORTRAN = 1u << 2 };

/* Strides and offset are in elements. */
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

/* Non-strided collections (map, list, deque). Element types come from the GAD, hence the untyped slots. */
typedef struct xp_accessor {
	void *ctx;
	xp_status (*size)(void *ctx, size_t *out, xp_error **err);
	xp_status (*get)(void *ctx, size_t index, void *out, xp_error **err);
	xp_status (*set)(void *ctx, size_t index, const void *value, xp_error **err);		      /* optional */
	xp_status (*iterate)(void *ctx, xp_status (*visit)(void *user, const void *elem), void *user, /* optional */
	    xp_error **err);
	xp_release release;
} xp_accessor;

/* ---- callbacks (Phase 6) ---------------------------------------------------------------- */

/* `fn` is a consumer-supplied trampoline whose real signature is fixed by the GAD, so it is cast at the call site.
 * A trampoline must never let a consumer-language error unwind through provider frames: it returns xp_status. */
typedef struct xp_callback {
	void (*fn)(void);
	void *userdata;
	void (*release)(void *userdata);
} xp_callback;

#ifdef __cplusplus
}
#endif

#endif /* XPORT_ABI_H */
