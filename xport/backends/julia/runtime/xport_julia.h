/* clang-format Language: C */

#ifndef XPORT_JULIA_H
#define XPORT_JULIA_H

#include <float.h>
#include <limits.h>
#include <math.h>
#include <pthread.h>
#include <setjmp.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include <julia.h>

#include "xport_abi.h"

#if defined(__GNUC__)
#define XP_JL_UNUSED __attribute__((unused))
#define XP_JL_NORETURN __attribute__((noreturn))
#else
#define XP_JL_UNUSED
#define XP_JL_NORETURN
#endif

#if JULIA_VERSION_MAJOR == 1 && JULIA_VERSION_MINOR < 11
#define XP_JL_ARRAY_DATA(array, type) ((type *)(((jl_array_t *)(array))->data))
#else
#define XP_JL_ARRAY_DATA(array, type) jl_array_data((jl_array_t *)(array), type)
#endif

#define XP_JL_ARRAY(array) ((jl_array_t *)(array))
#define XP_JL_NFIELDS(value) jl_datatype_nfields((jl_datatype_t *)jl_typeof(value))

static jl_module_t *xp_jl_runtime;
static jl_module_t *xp_jl_package;
static jl_value_t *xp_jl_handle_type;

enum {
	XP_JL_OTHER = 0,
	XP_JL_LOGICAL,
	XP_JL_INTEGER,
	XP_JL_REAL,
	XP_JL_STRING,
	XP_JL_SYMBOL,
	XP_JL_RECORD,
	XP_JL_TUPLE,
	XP_JL_LIST
};

typedef struct xp_jl_frame {
	jmp_buf jump;
	struct xp_jl_frame *previous;
	size_t mark;
	xp_release release;
	char kind[24];
	char message[1024];
	char type_name[96];
} xp_jl_frame;

/* The provider runs without holding the Julia GC, so it must not touch Julia values. The region records the thread's
 * GC state so that a callback can briefly return to Julia and then go back to the provider. */
typedef struct xp_jl_provider_region {
	jl_ptls_t ptls;
	int8_t state;
	struct xp_jl_provider_region *previous;
} xp_jl_provider_region;

static _Thread_local xp_jl_frame *xp_jl_top;
static _Thread_local xp_jl_provider_region *xp_jl_provider_top;
static _Thread_local jl_array_t *xp_jl_arena_array;
static _Thread_local int xp_jl_expected_kind = XP_JL_REAL;

XP_JL_UNUSED static jl_value_t *xp_jl_helper(const char *name) {
	jl_value_t *function = jl_get_global(xp_jl_runtime, jl_symbol(name));
	if (function == NULL) {
		fprintf(stderr, "xport: the Julia runtime lacks %s\n", name);
		abort();
	}

	return function;
}

XP_JL_UNUSED static jl_array_t *xp_jl_arena(void) {
	if (xp_jl_arena_array == NULL) {
		jl_array_t *created = jl_alloc_array_1d(jl_apply_array_type((jl_value_t *)jl_any_type, 1), 0);
		JL_GC_PUSH1(&created);
		jl_value_t *registered = jl_call1(xp_jl_helper("register_arena"), (jl_value_t *)created);
		JL_GC_POP();
		if (registered == NULL) {
			fprintf(stderr, "xport: cannot register a thread arena\n");
			abort();
		}

		xp_jl_arena_array = created;
	}

	return xp_jl_arena_array;
}

XP_JL_UNUSED static jl_value_t *xp_jl_keep(jl_value_t *value) {
	JL_GC_PUSH1(&value);
	jl_array_ptr_1d_push(xp_jl_arena(), value);
	JL_GC_POP();
	return value;
}

XP_JL_UNUSED static void xp_jl_truncate(size_t mark) {
	jl_array_t *arena = xp_jl_arena();
	const size_t length = jl_array_len(arena);
	if (length > mark) {
		jl_array_del_end(arena, length - mark);
	}
}

XP_JL_UNUSED static void xp_jl_provider_enter(xp_jl_provider_region *region) {
	region->ptls = jl_current_task->ptls;
	region->previous = xp_jl_provider_top;
	xp_jl_provider_top = region;
	region->state = jl_gc_safe_enter(region->ptls);
}

XP_JL_UNUSED static void xp_jl_provider_leave(xp_jl_provider_region *region) {
	jl_gc_safe_leave(region->ptls, region->state);
	xp_jl_provider_top = region->previous;
}

/* A provider call that reaches Julia again runs with the GC held, then returns to the provider. The region is off the
 * stack while Julia runs, so a nested provider call cannot resume it twice. */
XP_JL_UNUSED static xp_jl_provider_region *xp_jl_provider_resume(void) {
	xp_jl_provider_region *region = xp_jl_provider_top;
	if (region != NULL) {
		xp_jl_provider_top = region->previous;
		jl_gc_safe_leave(region->ptls, region->state);
	}

	return region;
}

XP_JL_UNUSED static void xp_jl_provider_pause(xp_jl_provider_region *region) {
	if (region != NULL) {
		region->state = jl_gc_safe_enter(region->ptls);
		xp_jl_provider_top = region;
	}
}

XP_JL_UNUSED static void xp_jl_push(xp_jl_frame *frame) {
	frame->previous = xp_jl_top;
	frame->mark = jl_array_len(xp_jl_arena());
	frame->release = (xp_release){NULL, NULL};
	frame->kind[0] = '\0';
	frame->message[0] = '\0';
	frame->type_name[0] = '\0';
	xp_jl_top = frame;
}

XP_JL_UNUSED static void xp_jl_leave(xp_jl_frame *frame, jl_value_t **result) {
	xp_jl_top = frame->previous;
	JL_GC_PUSH1(result);
	xp_jl_truncate(frame->mark);
	JL_GC_POP();
}

XP_JL_UNUSED static void xp_jl_recover(xp_jl_frame *frame) {
	if (frame->release.fn != NULL) {
		const xp_release release = frame->release;
		frame->release = (xp_release){NULL, NULL};
		release.fn(release.ctx);
	}

	xp_jl_truncate(frame->mark);
}

/* Only C frames of this runtime are jumped over, never Julia ones. */
XP_JL_UNUSED XP_JL_NORETURN static void xp_jl_fail(const char *kind, const char *message, const char *type_name) {
	xp_jl_frame *frame = xp_jl_top;
	if (frame == NULL) {
		fprintf(stderr, "xport: %s\n", message);
		abort();
	}

	snprintf(frame->kind, sizeof frame->kind, "%s", kind);
	snprintf(frame->message, sizeof frame->message, "%s", message);
	snprintf(frame->type_name, sizeof frame->type_name, "%s", type_name);
	xp_jl_top = frame->previous;
	longjmp(frame->jump, 1);
}

XP_JL_UNUSED static jl_value_t *xp_jl_unwind(xp_jl_frame *frame) {
	xp_jl_recover(frame);
	jl_value_t *kind = NULL, *message = NULL, *type_name = NULL;
	JL_GC_PUSH3(&kind, &message, &type_name);
	kind = jl_cstr_to_string(frame->kind);
	message = jl_cstr_to_string(frame->message);
	type_name = jl_cstr_to_string(frame->type_name);
	jl_value_t *args[3] = {kind, message, type_name};
	jl_value_t *exception = jl_call(xp_jl_helper("make_error"), args, 3);
	if (exception == NULL) {
		exception = jl_exception_occurred();
	}

	JL_GC_POP();
	jl_throw(exception);
	return NULL;
}

XP_JL_UNUSED static const char *xp_jl_kind_name(xp_status status) {
	switch ((xp_error_kind)status) {
	case XP_ERR_EXCEPTION:
		return "exception";
	case XP_ERR_INVALID_ARGUMENT:
		return "invalid_argument";
	case XP_ERR_NULL_DEREF:
		return "null_deref";
	case XP_ERR_WRONG_TYPE:
		return "wrong_type";
	case XP_ERR_UNSUPPORTED:
		return "unsupported";
	case XP_ERR_CONSTRAINT:
		return "constraint";
	case XP_ERR_RESULT_CONSTRAINT:
		return "result_constraint";
	case XP_OK:
		break;
	}

	return "error";
}

XP_JL_UNUSED XP_JL_NORETURN static void xp_jl_fail_exception(void) {
	jl_value_t *exception = jl_exception_occurred();
	char message[1024] = "a Julia error occurred";
	JL_GC_PUSH1(&exception);
	jl_value_t *text = jl_call1(xp_jl_helper("error_message"), exception);
	if (text != NULL && jl_is_string(text)) {
		snprintf(message, sizeof message, "%s", jl_string_ptr(text));
	}

	JL_GC_POP();
	jl_exception_clear();
	xp_jl_fail("exception", message, "");
}

XP_JL_UNUSED static jl_value_t *xp_jl_call(const char *helper, jl_value_t **args, uint32_t count) {
	jl_value_t *result = jl_call(xp_jl_helper(helper), args, count);
	if (result == NULL) {
		xp_jl_fail_exception();
	}

	return xp_jl_keep(result);
}

XP_JL_UNUSED XP_JL_NORETURN static void xp_jl_argument_error(const char *fn, const char *arg, const char *what) {
	char message[512];
	snprintf(message, sizeof message, "%s(): argument '%s' %s", fn, arg, what); /* TODO(liv): realloc */
	xp_jl_fail("invalid_argument", message, "");
}

XP_JL_UNUSED XP_JL_NORETURN static void xp_jl_result_error(const char *fn, const char *what) {
	char message[512];
	snprintf(message, sizeof message, "%s(): the result %s", fn, what); /* TODO(liv): realloc */
	xp_jl_fail("invalid_argument", message, "");
}

XP_JL_UNUSED XP_JL_NORETURN static void xp_jl_raise_export_error(const char *fn, xp_status status, xp_error *err) {
	const char *kind = err != NULL ? xp_jl_kind_name(err->kind) : xp_jl_kind_name(status);
	const char *text = err != NULL && err->message != NULL ? err->message : "the provider reported an error";
	const char *subject = err != NULL && err->subject != NULL ? err->subject : "";
	char type_name[96];
	char message[512];
	snprintf(type_name, sizeof type_name, "%s", err != NULL && err->type_name != NULL ? err->type_name : "");
	if (fn != NULL && err != NULL && err->kind == XP_ERR_RESULT_CONSTRAINT) {
		if (strcmp(subject, "result") == 0) {
			snprintf(message, sizeof message, "%s(): the result %s", fn, text); /* TODO(liv): realloc */
		} else {
			snprintf(message, sizeof message, "%s(): output '%s' %s", fn, subject,
				 text); /* TODO(liv): realloc */
		}
	} else if (fn != NULL && subject[0] != '\0') {
		snprintf(message, sizeof message, "%s(): argument '%s' %s", fn, subject, text); /* TODO(liv): realloc */
	} else {
		snprintf(message, sizeof message, "%s", text);
	}

	xp_error_free(err);
	xp_jl_fail(kind, message, type_name);
}

/* A converter reports a rejection and how inexact an accepted value was through a verdict, so that
 * overload dispatch can score a candidate by running its converter. */
typedef struct xp_jl_verdict {
	double cost;
	char path[256];
	char what[192];
} xp_jl_verdict;

XP_JL_UNUSED static int xp_jl_reject(xp_jl_verdict *verdict, const char *arg, const char *what) {
	snprintf(verdict->path, sizeof verdict->path, "%s", arg);
	snprintf(verdict->what, sizeof verdict->what, "%s", what);
	return 0;
}

XP_JL_UNUSED static void xp_jl_note_cost(xp_jl_verdict *verdict, double cost) {
	if (verdict->cost < cost) {
		verdict->cost = cost;
	}
}

XP_JL_UNUSED static double xp_jl_cost_enter(xp_jl_verdict *verdict) {
	const double outer = verdict->cost;
	verdict->cost = 0;
	return outer;
}

XP_JL_UNUSED static void xp_jl_cost_leave(xp_jl_verdict *verdict, double outer, double penalty) {
	const double inner = verdict->cost + penalty;
	verdict->cost = outer > inner ? outer : inner;
}

XP_JL_UNUSED static int xp_jl_not_kind(xp_jl_verdict *verdict, jl_value_t *x, const char *arg, const char *expected) {
	char what[160];
	snprintf(what, sizeof what, "must be %s, not %s", expected, jl_typeof_str(x));
	return xp_jl_reject(verdict, arg, what);
}

XP_JL_UNUSED XP_JL_NORETURN static void xp_jl_raise_verdict(const char *fn, const xp_jl_verdict *verdict) {
	xp_jl_argument_error(fn, verdict->path, verdict->what);
}

XP_JL_UNUSED static int xp_jl_single(jl_value_t *x, xp_jl_verdict *verdict, const char *arg) {
	(void)x;
	(void)verdict;
	(void)arg;
	return 1;
}

/* An integer that fits 32 bits reads as an integer whatever its width, so `f(3)` reaches an `int` overload; wider
 * ones read as doubles, which are exact up to 2^53 and NaN beyond it. */
#define XP_JL_EXACT_LIMIT 9007199254740992LL

XP_JL_UNUSED static int xp_jl_element_tag(jl_value_t *type) {
	if (type == (jl_value_t *)jl_bool_type) {
		return XP_JL_LOGICAL;
	}

	if (type == (jl_value_t *)jl_int8_type || type == (jl_value_t *)jl_int16_type ||
	    type == (jl_value_t *)jl_int32_type || type == (jl_value_t *)jl_uint8_type ||
	    type == (jl_value_t *)jl_uint16_type) {
		return XP_JL_INTEGER;
	}

	if (type == (jl_value_t *)jl_int64_type || type == (jl_value_t *)jl_uint32_type ||
	    type == (jl_value_t *)jl_uint64_type || type == (jl_value_t *)jl_float32_type ||
	    type == (jl_value_t *)jl_float64_type) {
		return XP_JL_REAL;
	}

	if (type == (jl_value_t *)jl_string_type) {
		return XP_JL_STRING;
	}

	if (type == (jl_value_t *)jl_symbol_type) {
		return XP_JL_SYMBOL;
	}

	return XP_JL_LIST;
}

XP_JL_UNUSED static int xp_jl_tag(jl_value_t *x) {
	jl_value_t *type = jl_typeof(x);
	if (jl_is_array(x)) {
		if (jl_array_len(XP_JL_ARRAY(x)) == 0 && jl_array_eltype(x) == (jl_value_t *)jl_any_type) {
			return xp_jl_expected_kind;
		}

		return xp_jl_element_tag(jl_array_eltype(x));
	}

	if (type == (jl_value_t *)jl_int64_type) {
		const int64_t v = jl_unbox_int64(x);
		return v >= INT32_MIN && v <= INT32_MAX ? XP_JL_INTEGER : XP_JL_REAL;
	}

	if (type == (jl_value_t *)jl_uint32_type) {
		return jl_unbox_uint32(x) <= (uint32_t)INT32_MAX ? XP_JL_INTEGER : XP_JL_REAL;
	}

	if (type == (jl_value_t *)jl_uint64_type) {
		return jl_unbox_uint64(x) <= (uint64_t)INT32_MAX ? XP_JL_INTEGER : XP_JL_REAL;
	}

	if (jl_is_tuple(x)) {
		return XP_JL_TUPLE;
	}

	if (jl_is_namedtuple(x)) {
		return XP_JL_RECORD;
	}

	const int tag = xp_jl_element_tag(type);
	if (tag != XP_JL_LIST) {
		return tag;
	}

	if (jl_is_structtype(type) && type != xp_jl_handle_type && XP_JL_NFIELDS(x) > 0) {
		return XP_JL_RECORD;
	}

	return XP_JL_OTHER;
}

XP_JL_UNUSED static int xp_jl_logical(jl_value_t *x) { return jl_unbox_bool(x) != 0; }

XP_JL_UNUSED static int xp_jl_integer(jl_value_t *x) {
	jl_value_t *type = jl_typeof(x);
	if (type == (jl_value_t *)jl_int8_type) {
		return jl_unbox_int8(x);
	}

	if (type == (jl_value_t *)jl_int16_type) {
		return jl_unbox_int16(x);
	}

	if (type == (jl_value_t *)jl_int32_type) {
		return jl_unbox_int32(x);
	}

	if (type == (jl_value_t *)jl_uint8_type) {
		return jl_unbox_uint8(x);
	}

	if (type == (jl_value_t *)jl_uint16_type) {
		return jl_unbox_uint16(x);
	}

	if (type == (jl_value_t *)jl_int64_type) {
		return (int)jl_unbox_int64(x);
	}

	if (type == (jl_value_t *)jl_uint32_type) {
		return (int)jl_unbox_uint32(x);
	}

	return (int)jl_unbox_uint64(x);
}

XP_JL_UNUSED static double xp_jl_exact(int64_t v) {
	return v >= -XP_JL_EXACT_LIMIT && v <= XP_JL_EXACT_LIMIT ? (double)v : NAN;
}

XP_JL_UNUSED static double xp_jl_real(jl_value_t *x) {
	jl_value_t *type = jl_typeof(x);
	if (type == (jl_value_t *)jl_float64_type) {
		return jl_unbox_float64(x);
	}

	if (type == (jl_value_t *)jl_float32_type) {
		return (double)jl_unbox_float32(x);
	}

	if (type == (jl_value_t *)jl_int64_type) {
		return xp_jl_exact(jl_unbox_int64(x));
	}

	if (type == (jl_value_t *)jl_uint32_type) {
		return (double)jl_unbox_uint32(x);
	}

	if (type == (jl_value_t *)jl_uint64_type) {
		const uint64_t v = jl_unbox_uint64(x);
		return v <= (uint64_t)XP_JL_EXACT_LIMIT ? (double)v : NAN;
	}

	return (double)xp_jl_integer(x);
}

XP_JL_UNUSED static const int *xp_jl_int32_data(jl_value_t *x) {
	return jl_array_eltype(x) == (jl_value_t *)jl_int32_type ? XP_JL_ARRAY_DATA(x, const int) : NULL;
}

XP_JL_UNUSED static const double *xp_jl_float64_data(jl_value_t *x) {
	return jl_array_eltype(x) == (jl_value_t *)jl_float64_type ? XP_JL_ARRAY_DATA(x, const double) : NULL;
}

XP_JL_UNUSED static int xp_jl_logical_at(jl_value_t *x, int64_t i) {
	return XP_JL_ARRAY_DATA(x, const uint8_t)[i] != 0;
}

XP_JL_UNUSED static int xp_jl_integer_at(jl_value_t *x, int64_t i) {
	jl_value_t *type = jl_array_eltype(x);
	if (type == (jl_value_t *)jl_int8_type) {
		return XP_JL_ARRAY_DATA(x, const int8_t)[i];
	}

	if (type == (jl_value_t *)jl_int16_type) {
		return XP_JL_ARRAY_DATA(x, const int16_t)[i];
	}

	if (type == (jl_value_t *)jl_int32_type) {
		return XP_JL_ARRAY_DATA(x, const int32_t)[i];
	}

	if (type == (jl_value_t *)jl_uint8_type) {
		return XP_JL_ARRAY_DATA(x, const uint8_t)[i];
	}

	return XP_JL_ARRAY_DATA(x, const uint16_t)[i];
}

XP_JL_UNUSED static double xp_jl_real_at(jl_value_t *x, int64_t i) {
	jl_value_t *type = jl_array_eltype(x);
	if (type == (jl_value_t *)jl_float64_type) {
		return XP_JL_ARRAY_DATA(x, const double)[i];
	}

	if (type == (jl_value_t *)jl_float32_type) {
		return (double)XP_JL_ARRAY_DATA(x, const float)[i];
	}

	if (type == (jl_value_t *)jl_int64_type) {
		return xp_jl_exact(XP_JL_ARRAY_DATA(x, const int64_t)[i]);
	}

	if (type == (jl_value_t *)jl_uint32_type) {
		return (double)XP_JL_ARRAY_DATA(x, const uint32_t)[i];
	}

	if (type == (jl_value_t *)jl_uint64_type) {
		const uint64_t v = XP_JL_ARRAY_DATA(x, const uint64_t)[i];
		return v <= (uint64_t)XP_JL_EXACT_LIMIT ? (double)v : NAN;
	}

	return NAN;
}

#define xp_jl_box_integer(v)                                                                                           \
	_Generic((v),                                                                                                  \
	    int8_t: jl_box_int8,                                                                                       \
	    uint8_t: jl_box_uint8,                                                                                     \
	    int16_t: jl_box_int16,                                                                                     \
	    uint16_t: jl_box_uint16,                                                                                   \
	    default: jl_box_int32)(v)

#define xp_jl_box_real(v)                                                                                              \
	_Generic((v),                                                                                                  \
	    float: jl_box_float32,                                                                                     \
	    uint32_t: jl_box_uint32,                                                                                   \
	    int64_t: jl_box_int64,                                                                                     \
	    uint64_t: jl_box_uint64,                                                                                   \
	    default: jl_box_float64)(v)

XP_JL_UNUSED static int xp_jl_is_absent(jl_value_t *x) {
	return x == jl_nothing || strcmp(jl_typeof_str(x), "Missing") == 0;
}

XP_JL_UNUSED static int xp_jl_valid_utf8(const char *s, size_t len) {
	const unsigned char *p = (const unsigned char *)s;
	size_t i = 0;
	while (i < len) {
		unsigned char c = p[i];
		size_t extra;
		uint32_t min, cp;
		if (c < 0x80) {
			i++;
			continue;
		} else if ((c & 0xE0) == 0xC0) {
			extra = 1, min = 0x80, cp = c & 0x1F;
		} else if ((c & 0xF0) == 0xE0) {
			extra = 2, min = 0x800, cp = c & 0x0F;
		} else if ((c & 0xF8) == 0xF0) {
			extra = 3, min = 0x10000, cp = c & 0x07;
		} else {
			return 0;
		}

		if (i + extra >= len) {
			return 0;
		}

		for (size_t k = 1; k <= extra; k++) {
			if ((p[i + k] & 0xC0) != 0x80) {
				return 0;
			}

			cp = (cp << 6) | (p[i + k] & 0x3F);
		}

		if (cp < min || cp > 0x10FFFF || (cp >= 0xD800 && cp <= 0xDFFF)) {
			return 0;
		}

		i += extra + 1;
	}

	return 1;
}

/* A string is viewed in place: its argument stays rooted by the caller for the whole call. */
XP_JL_UNUSED static int xp_jl_try_arg_str(jl_value_t *x, xp_str *out, xp_jl_verdict *verdict, const char *arg) {
	if (!jl_is_string(x)) {
		return xp_jl_not_kind(verdict, x, arg, "a string");
	}

	const char *text = jl_string_ptr(x);
	const size_t len = jl_string_len(x);
	if (!xp_jl_valid_utf8(text, len)) {
		return xp_jl_reject(verdict, arg, "must be valid UTF-8 text");
	}

	out->data = text;
	out->len = len;
	return 1;
}

XP_JL_UNUSED static xp_str xp_jl_arg_str(jl_value_t *x, const char *fn, const char *arg) {
	xp_str out = {NULL, 0};
	xp_jl_verdict verdict = {0};
	if (!xp_jl_try_arg_str(x, &out, &verdict, arg)) {
		xp_jl_raise_verdict(fn, &verdict);
	}

	return out;
}

XP_JL_UNUSED static jl_value_t *xp_jl_ret_str(xp_str s, const char *fn) {
	if (s.len > 0 && (s.data == NULL || !xp_jl_valid_utf8(s.data, s.len))) {
		xp_jl_result_error(fn, "must be valid UTF-8 text");
	}

	return xp_jl_keep(jl_pchar_to_string(s.len > 0 ? s.data : "", s.len));
}

XP_JL_UNUSED static void *xp_jl_alloc(size_t count, size_t size) {
	if (size != 0 && count > (SIZE_MAX / 2 - 8) / size) {
		xp_jl_fail("invalid_argument", "xport: an allocation is too large", "");
	}

	const size_t words = (count * size + 7) / 8;
	jl_array_t *block = jl_alloc_array_1d(jl_apply_array_type((jl_value_t *)jl_uint64_type, 1), words);
	xp_jl_keep((jl_value_t *)block);
	return XP_JL_ARRAY_DATA(block, void);
}

XP_JL_UNUSED static jl_value_t *xp_jl_alloc_vector(int kind, int64_t count) {
	jl_value_t *element = (jl_value_t *)jl_any_type;
	switch (kind) {
	case XP_JL_LOGICAL:
		element = (jl_value_t *)jl_bool_type;
		break;
	case XP_JL_INTEGER:
		element = (jl_value_t *)jl_int32_type;
		break;
	case XP_JL_REAL:
		element = (jl_value_t *)jl_float64_type;
		break;
	case XP_JL_STRING:
		element = (jl_value_t *)jl_string_type;
		break;
	case XP_JL_SYMBOL:
		element = (jl_value_t *)jl_symbol_type;
		break;
	default:
		break;
	}

	jl_array_t *vector = jl_alloc_array_1d(jl_apply_array_type(element, 1), (size_t)count);
	xp_jl_keep((jl_value_t *)vector);
	if (element == (jl_value_t *)jl_any_type) {
		for (int64_t i = 0; i < count; ++i) {
			jl_array_ptr_set(vector, (size_t)i, jl_nothing);
		}
	}

	return (jl_value_t *)vector;
}

XP_JL_UNUSED static jl_value_t *xp_jl_slots(size_t count) { return xp_jl_alloc_vector(XP_JL_LIST, (int64_t)count); }

XP_JL_UNUSED static void xp_jl_set_slot(jl_value_t *slots, size_t i, jl_value_t *value) {
	jl_array_ptr_set(XP_JL_ARRAY(slots), i, value);
}

XP_JL_UNUSED static jl_value_t *xp_jl_get_slot(jl_value_t *slots, size_t i) {
	return jl_array_ptr_ref(XP_JL_ARRAY(slots), i);
}

XP_JL_UNUSED static void xp_jl_set_item(jl_value_t *vector, size_t i, jl_value_t *value) {
	jl_array_ptr_set(XP_JL_ARRAY(vector), i, value);
}

XP_JL_UNUSED static jl_value_t *xp_jl_item(jl_value_t *x, int64_t i) {
	jl_value_t *index = jl_box_int64(i + 1);
	JL_GC_PUSH1(&index);
	jl_value_t *item = jl_call2(jl_get_function(jl_base_module, "getindex"), x, index);
	JL_GC_POP();
	if (item == NULL) {
		xp_jl_fail_exception();
	}

	return xp_jl_keep(item);
}

XP_JL_UNUSED static jl_value_t *xp_jl_symbols(const char *const *names, size_t count) {
	jl_array_t *symbols = jl_alloc_array_1d(jl_apply_array_type((jl_value_t *)jl_symbol_type, 1), count);
	xp_jl_keep((jl_value_t *)symbols);
	for (size_t i = 0; i < count; ++i) {
		jl_array_ptr_set(symbols, i, (jl_value_t *)jl_symbol(names[i]));
	}

	return (jl_value_t *)symbols;
}

XP_JL_UNUSED static jl_value_t *xp_jl_record(jl_value_t *slots, const char *const *names) {
	jl_value_t *symbols = xp_jl_symbols(names, jl_array_len(XP_JL_ARRAY(slots)));
	jl_value_t *args[2] = {symbols, slots};
	return xp_jl_call("make_record", args, 2);
}

XP_JL_UNUSED static jl_value_t *xp_jl_struct(jl_value_t *slots, const char *name) {
	jl_value_t *constructor = jl_get_global(xp_jl_package, jl_symbol(name));
	if (constructor == NULL) {
		xp_jl_fail("invalid_argument", "xport: a generated record type is missing", "");
	}

	jl_value_t *result =
	    jl_call(constructor, XP_JL_ARRAY_DATA(slots, jl_value_t *), (uint32_t)jl_array_len(XP_JL_ARRAY(slots)));
	if (result == NULL) {
		xp_jl_fail_exception();
	}

	return xp_jl_keep(result);
}

XP_JL_UNUSED static jl_value_t *xp_jl_tuple(jl_value_t *slots) {
	jl_value_t *args[1] = {slots};
	return xp_jl_call("make_tuple", args, 1);
}

XP_JL_UNUSED static int xp_jl_list(jl_value_t *x, size_t n, xp_jl_verdict *verdict, const char *arg) {
	const int tag = xp_jl_tag(x);
	if (tag != XP_JL_TUPLE && tag != XP_JL_RECORD) {
		return xp_jl_not_kind(verdict, x, arg, "a tuple or a record");
	}

	if ((size_t)XP_JL_NFIELDS(x) != n) {
		char what[96];
		snprintf(what, sizeof what, "must have %ld elements, not %ld", (long)n,
			 (long)XP_JL_NFIELDS(x)); /* TODO(liv): realloc */
		return xp_jl_reject(verdict, arg, what);
	}

	return 1;
}

XP_JL_UNUSED static void xp_jl_check_list(jl_value_t *x, size_t n, const char *fn, const char *arg) {
	xp_jl_verdict verdict = {0};
	if (!xp_jl_list(x, n, &verdict, arg)) {
		xp_jl_raise_verdict(fn, &verdict);
	}
}

XP_JL_UNUSED static jl_value_t *xp_jl_nth(jl_value_t *x, size_t i) { return xp_jl_keep(jl_get_nth_field(x, i)); }

XP_JL_UNUSED static int xp_jl_try_field(jl_value_t *x, const char *name, jl_value_t **out, xp_jl_verdict *verdict,
					const char *arg) {
	jl_value_t *type = jl_typeof(x);
	if (jl_is_datatype(type)) {
		const int index = jl_field_index((jl_datatype_t *)type, jl_symbol(name), 0);
		if (index >= 0) {
			*out = xp_jl_keep(jl_get_nth_field(x, (size_t)index));
			return 1;
		}
	}

	char what[192];
	snprintf(what, sizeof what, "must have a field named '%s'", name);
	return xp_jl_reject(verdict, arg, what);
}

XP_JL_UNUSED static jl_value_t *xp_jl_field(jl_value_t *x, const char *name, const char *fn, const char *arg) {
	xp_jl_verdict verdict = {0};
	jl_value_t *out = jl_nothing;
	if (!xp_jl_try_field(x, name, &out, &verdict, arg)) {
		xp_jl_raise_verdict(fn, &verdict);
	}

	return out;
}

XP_JL_UNUSED static int xp_jl_index_valid(jl_value_t *tag) {
	return !jl_is_array(tag) && xp_jl_tag(tag) == XP_JL_INTEGER;
}

XP_JL_UNUSED static int64_t xp_jl_index_value(jl_value_t *tag) { return (int64_t)xp_jl_integer(tag); }

typedef struct xp_jl_enumerator {
	const char *name;
	int64_t value;
} xp_jl_enumerator;

XP_JL_UNUSED static int xp_jl_try_enum(jl_value_t *x, const xp_jl_enumerator *table, size_t n, int64_t *out,
				       xp_jl_verdict *verdict, const char *arg) {
	xp_str s = {NULL, 0};
	if (jl_is_symbol(x)) {
		s.data = jl_symbol_name((jl_sym_t *)x);
		s.len = strlen(s.data);
	} else if (!xp_jl_try_arg_str(x, &s, verdict, arg)) {
		return 0;
	}

	for (size_t i = 0; i < n; i++) {
		if (strlen(table[i].name) == s.len && memcmp(table[i].name, s.data, s.len) == 0) {
			*out = table[i].value;
			return 1;
		}
	}

	char what[512];
	size_t used = (size_t)snprintf(what, sizeof what, "must be one of:");
	for (size_t i = 0; i < n && used < sizeof what; i++) { /* TODO(liv): realloc */
		used += (size_t)snprintf(what + used, sizeof what - used, " '%s'", table[i].name);
	}

	return xp_jl_reject(verdict, arg, what);
}

XP_JL_UNUSED static jl_value_t *xp_jl_ret_enum(int64_t v, const xp_jl_enumerator *table, size_t n, const char *fn) {
	for (size_t i = 0; i < n; i++) {
		if (table[i].value == v) {
			return (jl_value_t *)jl_symbol(table[i].name);
		}
	}

	char what[96];
	snprintf(what, sizeof what, "is the enum value %lld, which has no name", (long long)v); /* TODO(liv): realloc */
	xp_jl_result_error(fn, what);
	return NULL;
}

/* Mirrors the field layout of XportRuntime.Handle. */
typedef struct xp_jl_handle_object {
	void *ptr;
	const void *type;
	void (*finalizer)(jl_value_t *);
	uint8_t read_only;
	jl_value_t *parent;
} xp_jl_handle_object;

#define XP_JL_HANDLE(x) ((xp_jl_handle_object *)(x))

XP_JL_UNUSED static int xp_jl_is_handle(jl_value_t *x) { return jl_typeof(x) == xp_jl_handle_type; }

XP_JL_UNUSED static void xp_jl_set_handle_pointer(jl_value_t *handle, void *ptr) { XP_JL_HANDLE(handle)->ptr = ptr; }

XP_JL_UNUSED static void xp_jl_mark_read_only(jl_value_t *handle) { XP_JL_HANDLE(handle)->read_only = 1; }

XP_JL_UNUSED static jl_value_t *xp_jl_new_handle(const void *type, void (*finalizer)(jl_value_t *),
						 jl_value_t *parent) {
	jl_value_t *type_box = NULL, *finalizer_box = NULL;
	JL_GC_PUSH3(&type_box, &finalizer_box, &parent);
	type_box = jl_box_voidpointer((void *)type);
	finalizer_box = jl_box_voidpointer((void *)finalizer);
	jl_value_t *args[3] = {type_box, finalizer_box, parent};
	jl_value_t *handle = jl_call(xp_jl_helper("new_handle"), args, 3);
	JL_GC_POP();
	if (handle == NULL) {
		xp_jl_fail_exception();
	}

	return xp_jl_keep(handle);
}

XP_JL_UNUSED static jl_value_t *xp_jl_prepare_handle(const xp_type_info *type, jl_value_t *keep_alive,
						     void (*finalizer)(jl_value_t *)) {
	jl_value_t *handle = xp_jl_new_handle(type, finalizer, keep_alive);
	if (xp_jl_is_handle(keep_alive) && XP_JL_HANDLE(keep_alive)->read_only) {
		xp_jl_mark_read_only(handle);
	}

	return handle;
}

XP_JL_UNUSED static jl_value_t *xp_jl_retain_callback_handle_with_parent(xp_callback_handle value,
									 const xp_type_info *type,
									 void (*finalizer)(jl_value_t *),
									 jl_value_t *parent) {
	if (value.value.ptr == NULL) {
		return jl_nothing;
	}

	if (value.value.type != type || value.retain == NULL) {
		xp_jl_result_error("callback", "has an invalid borrowed handle");
	}

	jl_value_t *out = xp_jl_prepare_handle(type, parent, finalizer);
	if (!value.writable) {
		xp_jl_mark_read_only(out);
	}

	xp_handle handle = {NULL, NULL};
	xp_error *err = NULL;
	xp_status status = value.retain(value.value, &handle, &err);
	if (status != XP_OK) {
		xp_jl_raise_export_error(NULL, status, err);
	}

	xp_jl_set_handle_pointer(out, handle.ptr);
	return out;
}

XP_JL_UNUSED static jl_value_t *xp_jl_retain_callback_handle(xp_callback_handle value, const xp_type_info *type,
							     void (*finalizer)(jl_value_t *)) {
	return xp_jl_retain_callback_handle_with_parent(value, type, finalizer, jl_nothing);
}

typedef struct xp_jl_borrowed_result {
	jl_value_t *holder;
	jl_value_t **parents;
	size_t nparents;
} xp_jl_borrowed_result;

XP_JL_UNUSED static int xp_jl_try_handle(jl_value_t *x, xp_handle *out, xp_jl_verdict *verdict, const char *arg) {
	xp_handle h = {NULL, NULL};
	if (x != jl_nothing) {
		if (!xp_jl_is_handle(x)) {
			return xp_jl_not_kind(verdict, x, arg, "an object of a class from this package");
		}

		h.ptr = XP_JL_HANDLE(x)->ptr;
		h.type = (const xp_type_info *)XP_JL_HANDLE(x)->type;
	}

	*out = h;
	return 1;
}

XP_JL_UNUSED static xp_handle xp_jl_arg_handle(jl_value_t *x, const char *fn, const char *arg) {
	xp_handle h = {NULL, NULL};
	xp_jl_verdict verdict = {0};
	if (!xp_jl_try_handle(x, &h, &verdict, arg)) {
		xp_jl_raise_verdict(fn, &verdict);
	}

	return h;
}

typedef struct xp_jl_distance {
	const xp_type_info *type;
	int distance;
} xp_jl_distance;

XP_JL_UNUSED static jl_value_t *xp_jl_score_handle(jl_value_t *x, const xp_jl_distance *derived) {
	if (!xp_jl_is_handle(x)) {
		return xp_jl_keep(jl_box_float64(INFINITY));
	}

	const xp_type_info *type = (const xp_type_info *)XP_JL_HANDLE(x)->type;
	for (; derived->type != NULL; ++derived) {
		if (derived->type == type) {
			return xp_jl_keep(jl_box_float64(derived->distance));
		}
	}

	return xp_jl_keep(jl_box_float64(INFINITY));
}

XP_JL_UNUSED static void xp_jl_release_handle(jl_value_t *x, const xp_type_info *type,
					      xp_status (*release)(xp_handle, xp_error **), int explicit_release) {
	if (x == jl_nothing || (xp_jl_is_handle(x) && XP_JL_HANDLE(x)->ptr == NULL)) {
		return;
	}

	if (!xp_jl_is_handle(x) || XP_JL_HANDLE(x)->type != type) {
		if (explicit_release) {
			xp_jl_fail("wrong_type", "cannot release a handle of a different class", "");
		}

		return;
	}

	xp_handle h = {XP_JL_HANDLE(x)->ptr, type};
	XP_JL_HANDLE(x)->ptr = NULL;
	xp_error *err = NULL;
	xp_jl_provider_region region;
	xp_jl_provider_enter(&region);
	(void)release(h, &err);
	xp_jl_provider_leave(&region);
	xp_error_free(err);
}

/* Callback owners can be destroyed by provider threads. Only a Julia entry point may release the preserved
 * function. */
typedef struct xp_jl_callback_state {
	int64_t key;
	jl_value_t *function;
	pthread_t thread;
	size_t references;
	struct xp_jl_callback_state *next;
} xp_jl_callback_state;

static pthread_mutex_t xp_jl_callback_lock = PTHREAD_MUTEX_INITIALIZER;
static xp_jl_callback_state *xp_jl_callback_pending;

XP_JL_UNUSED static void xp_jl_drain_callbacks(void) {
	pthread_mutex_lock(&xp_jl_callback_lock);
	xp_jl_callback_state *state = xp_jl_callback_pending;
	xp_jl_callback_pending = NULL;
	pthread_mutex_unlock(&xp_jl_callback_lock);
	while (state != NULL) {
		xp_jl_callback_state *next = state->next;
		jl_value_t *key = NULL;
		JL_GC_PUSH1(&key);
		key = jl_box_int64(state->key);
		if (jl_call1(xp_jl_helper("unpreserve"), key) == NULL) {
			jl_exception_clear();
		}

		JL_GC_POP();
		free(state);
		state = next;
	}
}

XP_JL_UNUSED static void xp_jl_retain_callback(void *data) {
	xp_jl_callback_state *state = (xp_jl_callback_state *)data;
	pthread_mutex_lock(&xp_jl_callback_lock);
	++state->references;
	pthread_mutex_unlock(&xp_jl_callback_lock);
}

XP_JL_UNUSED static void xp_jl_release_callback(void *data) {
	xp_jl_callback_state *state = (xp_jl_callback_state *)data;
	pthread_mutex_lock(&xp_jl_callback_lock);
	if (--state->references == 0) {
		state->next = xp_jl_callback_pending;
		xp_jl_callback_pending = state;
	}

	pthread_mutex_unlock(&xp_jl_callback_lock);
}

XP_JL_UNUSED static void xp_jl_finalize_callback_argument(jl_value_t *holder) {
	void *state = XP_JL_HANDLE(holder)->ptr;
	if (state != NULL) {
		XP_JL_HANDLE(holder)->ptr = NULL;
		xp_jl_release_callback(state);
	}
}

XP_JL_UNUSED static int xp_jl_is_callable(jl_value_t *function) {
	jl_value_t *args[1] = {function};
	return jl_unbox_bool(xp_jl_call("is_callable", args, 1));
}

XP_JL_UNUSED static jl_value_t *xp_jl_prepare_callback_argument(jl_value_t *function, const char *fn, const char *arg) {
	if (function == jl_nothing) {
		return jl_nothing;
	}

	if (!xp_jl_is_callable(function)) {
		xp_jl_argument_error(fn, arg, "must be a function or nothing");
	}

	jl_value_t *holder = xp_jl_new_handle(NULL, xp_jl_finalize_callback_argument, jl_nothing);
	jl_value_t *args[1] = {function};
	const int64_t key = jl_unbox_int64(xp_jl_call("preserve", args, 1));
	xp_jl_callback_state *state = (xp_jl_callback_state *)malloc(sizeof(*state));
	if (state == NULL) {
		jl_value_t *boxed = xp_jl_keep(jl_box_int64(key));
		xp_jl_call("unpreserve", &boxed, 1);
		xp_jl_fail("invalid_argument", "xport: cannot allocate a callback", "");
	}

	*state = (xp_jl_callback_state){key, function, pthread_self(), 1, NULL};
	xp_jl_set_handle_pointer(holder, state);
	return holder;
}

XP_JL_UNUSED static xp_callback xp_jl_callback_argument(jl_value_t *holder, xp_callback_fn call) {
	if (holder == jl_nothing) {
		return (xp_callback){NULL, NULL, NULL, NULL};
	}

	return (xp_callback){call, XP_JL_HANDLE(holder)->ptr, xp_jl_retain_callback, xp_jl_release_callback};
}

typedef struct xp_jl_callback_call {
	xp_jl_callback_state *state;
	const void *const *args;
	const void *value;
	xp_callback_sink sink;
	void *context;
	xp_error **error;
	xp_status status;
	jl_value_t *(*body)(void *);
} xp_jl_callback_call;

XP_JL_UNUSED static xp_status xp_jl_run_callback_body(xp_jl_callback_call *call) {
	if (call->error != NULL) {
		*call->error = NULL;
	}

	xp_jl_provider_region *region = xp_jl_provider_resume();
	xp_jl_frame frame;
	xp_jl_push(&frame);
	if (setjmp(frame.jump) == 0) {
		jl_value_t *ignored = NULL;
		call->body(call);
		xp_jl_leave(&frame, &ignored);
		xp_jl_provider_pause(region);
		return call->status;
	}

	xp_jl_recover(&frame);
	if (call->error != NULL) {
		xp_error_free(*call->error);
		*call->error = xp_error_new(XP_ERR_EXCEPTION,
					    frame.message[0] ? frame.message : "a Julia callback failed", "", "");
	}

	xp_jl_provider_pause(region);
	return XP_ERR_EXCEPTION;
}

XP_JL_UNUSED static xp_status xp_jl_call_callback(void *data, const void *const *args, xp_callback_sink sink,
						  void *context, xp_error **error, jl_value_t *(*body)(void *)) {
	xp_jl_callback_state *state = (xp_jl_callback_state *)data;
	if (!pthread_equal(state->thread, pthread_self())) {
		if (error != NULL) {
			*error =
			    xp_error_new(XP_ERR_UNSUPPORTED, "Julia callback called from a foreign thread", "", "");
		}

		return XP_ERR_UNSUPPORTED;
	}

	xp_jl_callback_call call = {
	    .state = state, .args = args, .sink = sink, .context = context, .error = error, .body = body};

	return xp_jl_run_callback_body(&call);
}

XP_JL_UNUSED static xp_status xp_jl_receive_callback_result(void *context, const void *value, xp_error **error,
							    jl_value_t *(*body)(void *)) {
	xp_jl_callback_call call = {.value = value, .context = context, .error = error, .body = body};
	return xp_jl_run_callback_body(&call);
}

XP_JL_UNUSED static jl_value_t *xp_jl_invoke_function(jl_value_t *function, jl_value_t *args) {
	jl_value_t *result =
	    jl_call(function, XP_JL_ARRAY_DATA(args, jl_value_t *), (uint32_t)jl_array_len(XP_JL_ARRAY(args)));
	if (result == NULL) {
		xp_jl_fail_exception();
	}

	return xp_jl_keep(result);
}

/* Prepare the holder before entering the export shim, then move the returned callback into it. */
XP_JL_UNUSED static void xp_jl_finalize_callback_result(jl_value_t *holder) {
	xp_callback *slot = (xp_callback *)XP_JL_HANDLE(holder)->ptr;
	if (slot != NULL) {
		XP_JL_HANDLE(holder)->ptr = NULL;
		if (slot->release != NULL) {
			slot->release(slot->userdata);
		}

		free(slot);
	}
}

XP_JL_UNUSED static jl_value_t *xp_jl_prepare_callback_result(const char *tag) {
	jl_value_t *holder = xp_jl_new_handle(tag, xp_jl_finalize_callback_result, jl_nothing);
	xp_callback *slot = (xp_callback *)calloc(1, sizeof(*slot));
	if (slot == NULL) {
		xp_jl_fail("invalid_argument", "xport: cannot allocate a callback result", "");
	}

	xp_jl_set_handle_pointer(holder, slot);
	return holder;
}

XP_JL_UNUSED static xp_callback *xp_jl_callback_result(jl_value_t *holder, const char *tag) {
	if (!xp_jl_is_handle(holder) || XP_JL_HANDLE(holder)->ptr == NULL || XP_JL_HANDLE(holder)->type == NULL ||
	    strcmp((const char *)XP_JL_HANDLE(holder)->type, tag) != 0) {
		xp_jl_fail("invalid_argument", "xport: invalid callback handle", "");
	}

	return (xp_callback *)XP_JL_HANDLE(holder)->ptr;
}

typedef struct xp_jl_collection {
	void *data;
	size_t size;
} xp_jl_collection;

XP_JL_UNUSED static void *xp_jl_collection_buffer(void *data, size_t size) {
	xp_jl_collection *buffer = (xp_jl_collection *)xp_jl_alloc(1, sizeof(*buffer));
	buffer->data = data;
	buffer->size = size;
	return buffer;
}

XP_JL_UNUSED static xp_status xp_jl_collection_size(void *ctx, size_t *out, xp_error **err) {
	if (err != NULL) {
		*err = NULL;
	}

	if (out == NULL) {
		return XP_ERR_INVALID_ARGUMENT;
	}

	*out = ((const xp_jl_collection *)ctx)->size;
	return XP_OK;
}

XP_JL_UNUSED static xp_status xp_jl_collection_get(void *ctx, size_t i, void *out, xp_error **err, size_t width) {
	const xp_jl_collection *buffer = (const xp_jl_collection *)ctx;
	if (err != NULL) {
		*err = NULL;
	}

	if (out == NULL || i >= buffer->size) {
		return XP_ERR_INVALID_ARGUMENT;
	}

	memcpy(out, (const unsigned char *)buffer->data + i * width, width);
	return XP_OK;
}

XP_JL_UNUSED static int xp_jl_try_length(jl_value_t *x, int kind, int64_t *out, xp_jl_verdict *verdict,
					 const char *arg) {
	if (!jl_is_array(x) || jl_array_ndims(XP_JL_ARRAY(x)) != 1) {
		return xp_jl_reject(verdict, arg, "must be a vector of the declared element type");
	}

	const int numeric = kind == XP_JL_LOGICAL || kind == XP_JL_INTEGER || kind == XP_JL_REAL;
	if (numeric) {
		xp_jl_expected_kind = kind;
	}

	const size_t count = jl_array_len(XP_JL_ARRAY(x));
	if (count > 0) {
		const int actual = xp_jl_tag(x);
		const int numeric_actual = actual == XP_JL_LOGICAL || actual == XP_JL_INTEGER || actual == XP_JL_REAL;
		const int accepted =
		    numeric ? numeric_actual : (kind == XP_JL_LIST || actual == kind || actual == XP_JL_LIST);
		if (!accepted) {
			return xp_jl_reject(verdict, arg, "must be a vector of the declared element type");
		}
	}

	*out = (int64_t)count;
	return 1;
}

typedef struct xp_jl_array_storage {
	size_t shape;
	ptrdiff_t stride;
	int borrow;
} xp_jl_array_storage;

XP_JL_UNUSED static xp_array xp_jl_collection_array(const void *data, size_t size, xp_dtype dtype,
						    xp_jl_array_storage *storage) {
	if (storage == NULL) {
		storage = (xp_jl_array_storage *)xp_jl_alloc(1, sizeof(*storage));
	}

	storage->shape = size;
	storage->stride = 1;
	xp_array out = {(void *)data,
			dtype,
			1,
			&storage->shape,
			&storage->stride,
			0,
			1,
			size,
			XP_ARRAY_READONLY | XP_ARRAY_CONTIGUOUS | XP_ARRAY_FORTRAN,
			{NULL, NULL}};

	return out;
}

XP_JL_UNUSED static int64_t xp_jl_result_length(size_t size, const char *fn) {
	if (size > (size_t)INT64_MAX) {
		xp_jl_result_error(fn, "is too large for a Julia vector");
	}

	return (int64_t)size;
}

XP_JL_UNUSED static size_t xp_jl_array_size(xp_array array, xp_dtype dtype, const char *fn) {
	if (array.rank != 1 || array.dtype != dtype || array.shape == NULL || array.strides == NULL) {
		xp_jl_result_error(fn, "has an invalid array descriptor");
	}

	return array.shape[0];
}

XP_JL_UNUSED static void xp_jl_array_get(xp_array array, size_t i, void *out, size_t width, const char *fn) {
	size_t index = 0;
	if (array.data == NULL || !xp_array_index(&array, i, &index) || index > (SIZE_MAX - width) / width) {
		xp_jl_result_error(fn, "has an array index outside its backing buffer");
	}

	memcpy(out, (const unsigned char *)array.data + index * width, width);
}

XP_JL_UNUSED static int xp_jl_copy_dense_array(xp_array array, void *out, size_t width) {
	const void *data = xp_array_dense_data(&array, width);
	if (data == NULL) {
		return 0;
	}

	memcpy(out, data, array.shape[0] * width);
	return 1;
}

XP_JL_UNUSED static size_t xp_jl_accessor_size(xp_accessor accessor, const char *fn) {
	if (accessor.size == NULL || accessor.get == NULL) {
		xp_jl_result_error(fn, "has an invalid accessor descriptor");
	}

	size_t size = 0;
	xp_error *err = NULL;
	const xp_status status = accessor.size(accessor.ctx, &size, &err);
	if (status != XP_OK) {
		xp_jl_raise_export_error(fn, status, err);
	}

	xp_error_free(err);
	return size;
}

XP_JL_UNUSED static void xp_jl_accessor_get(xp_accessor accessor, size_t i, void *out, const char *fn) {
	xp_error *err = NULL;
	const xp_status status = accessor.get(accessor.ctx, i, out, &err);
	if (status != XP_OK) {
		xp_jl_raise_export_error(fn, status, err);
	}

	xp_error_free(err);
}

XP_JL_UNUSED static int xp_jl_valid_rows(jl_value_t *x, xp_jl_verdict *verdict, const char *arg) {
	if (!jl_is_array(x) || jl_array_ndims(XP_JL_ARRAY(x)) != 2) {
		return 1;
	}

	if (xp_jl_element_tag(jl_array_eltype(x)) == XP_JL_LIST) {
		return xp_jl_reject(verdict, arg, "must be an atomic matrix or a list of rows");
	}

	return 1;
}

XP_JL_UNUSED static jl_value_t *xp_jl_matrix_rows(jl_value_t *x) {
	if (!jl_is_array(x) || jl_array_ndims(XP_JL_ARRAY(x)) != 2) {
		return x;
	}

	return xp_jl_call("matrix_rows", &x, 1);
}

XP_JL_UNUSED static jl_value_t *xp_jl_rows_matrix(jl_value_t *x) { return xp_jl_call("rows_matrix", &x, 1); }

XP_JL_UNUSED static jl_value_t *xp_jl_convert_then_release(jl_value_t *(*convert)(void *), void *data,
							   xp_release release) {
	xp_jl_frame *frame = xp_jl_top;
	frame->release = release;
	jl_value_t *result = convert(data);
	frame->release = (xp_release){NULL, NULL};
	if (release.fn != NULL) {
		release.fn(release.ctx);
	}

	return result;
}

JL_DLLEXPORT void xp_jl_init(jl_value_t *runtime, jl_value_t *package) {
	xp_jl_runtime = (jl_module_t *)runtime;
	xp_jl_package = (jl_module_t *)package;
	xp_jl_handle_type = jl_get_global(xp_jl_runtime, jl_symbol("Handle"));
}

#endif
