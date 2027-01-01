/* clang-format Language: C */

#ifndef XPORT_R_H
#define XPORT_R_H

#include <float.h>
#include <limits.h>
#include <math.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include <R.h>
#include <R_ext/Rdynload.h>
#include <Rinternals.h>

#include <R_ext/Altrep.h>
#include <R_ext/Itermacros.h>

#include "xport_abi.h"

#if defined(__GNUC__)
#define XP_R_UNUSED __attribute__((unused))
#else
#define XP_R_UNUSED
#endif

XP_R_UNUSED static const char *xp_r_kind_name(xp_status status) {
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

XP_R_UNUSED static SEXP xp_r_condition(const char *kind, const char *message, const char *type_name) {
	char class_name[64];
	snprintf(class_name, sizeof class_name, "xport_error_%s", kind); /* TODO(liv): realloc */
	SEXP cond = PROTECT(Rf_allocVector(VECSXP, 3));
	SEXP names = PROTECT(Rf_allocVector(STRSXP, 3));
	SET_STRING_ELT(names, 0, Rf_mkChar("message"));
	SET_STRING_ELT(names, 1, Rf_mkChar("call"));
	SET_STRING_ELT(names, 2, Rf_mkChar("type_name"));
	Rf_setAttrib(cond, R_NamesSymbol, names);
	SET_VECTOR_ELT(cond, 0, Rf_ScalarString(Rf_mkCharCE(message, CE_UTF8)));
	SET_VECTOR_ELT(cond, 1, R_NilValue);
	SET_VECTOR_ELT(cond, 2, Rf_ScalarString(Rf_mkCharCE(type_name, CE_UTF8)));
	SEXP classes = PROTECT(Rf_allocVector(STRSXP, 4));
	SET_STRING_ELT(classes, 0, Rf_mkChar(class_name));
	SET_STRING_ELT(classes, 1, Rf_mkChar("xport_error"));
	SET_STRING_ELT(classes, 2, Rf_mkChar("error"));
	SET_STRING_ELT(classes, 3, Rf_mkChar("condition"));
	Rf_setAttrib(cond, R_ClassSymbol, classes);
	UNPROTECT(3);
	return cond;
}

XP_R_UNUSED static void xp_r_stop(SEXP cond) {
	PROTECT(cond);
	SEXP call = PROTECT(Rf_lang2(Rf_install("stop"), cond));
	Rf_eval(call, R_BaseEnv);
	UNPROTECT(2);
	Rf_error("xport: stop() returned");
}

typedef struct xp_r_export_error {
	const char *fn;
	xp_status status;
	xp_error *error;
} xp_r_export_error;

XP_R_UNUSED static SEXP xp_r_copy_export_error(void *data) {
	xp_r_export_error *failure = (xp_r_export_error *)data;
	xp_error *err = failure->error;
	const char *kind = err != NULL ? xp_r_kind_name(err->kind) : xp_r_kind_name(failure->status);
	const char *text = err != NULL && err->message != NULL ? err->message : "the provider reported an error";
	const char *subject = err != NULL && err->subject != NULL ? err->subject : "";
	const char *type_name = err != NULL && err->type_name != NULL ? err->type_name : "";
	char message[512];
	if (failure->fn != NULL && err != NULL && err->kind == XP_ERR_RESULT_CONSTRAINT) {
		if (strcmp(subject, "result") == 0) {
			snprintf(message, sizeof message, "%s(): the result %s", failure->fn,
				 text); /* TODO(liv): realloc */
		} else {
			snprintf(message, sizeof message, "%s(): output '%s' %s", failure->fn, subject,
				 text); /* TODO(liv): realloc */
		}

		text = message;
	} else if (failure->fn != NULL && subject[0] != '\0') {
		snprintf(message, sizeof message, "%s(): argument '%s' %s", failure->fn, subject,
			 text); /* TODO(liv): realloc */
		text = message;
	}

	return xp_r_condition(kind, text, type_name);
}

XP_R_UNUSED static void xp_r_free_export_error(void *data) { xp_error_free(((xp_r_export_error *)data)->error); }

XP_R_UNUSED static void xp_r_raise_export_error(const char *fn, xp_status status, xp_error *err) {
	xp_r_export_error failure = {fn, status, err};
	xp_r_stop(R_ExecWithCleanup(xp_r_copy_export_error, &failure, xp_r_free_export_error, &failure));
}

/* A converter reports a rejection and how inexact an accepted value was through a verdict, so that
 * overload dispatch can score a candidate by running its converter. */
/* TODO(liv): this is slow for big vectors and zeroes 460 bytes per call, to measure */
typedef struct xp_r_verdict {
	double cost;
	char path[256];
	char what[192];
} xp_r_verdict;

XP_R_UNUSED static int xp_r_reject(xp_r_verdict *verdict, const char *arg, const char *what) {
	snprintf(verdict->path, sizeof verdict->path, "%s", arg);
	snprintf(verdict->what, sizeof verdict->what, "%s", what);
	return 0;
}

XP_R_UNUSED static void xp_r_note_cost(xp_r_verdict *verdict, double cost) {
	if (verdict->cost < cost) {
		verdict->cost = cost;
	}
}

XP_R_UNUSED static double xp_r_cost_enter(xp_r_verdict *verdict) {
	const double outer = verdict->cost;
	verdict->cost = 0;
	return outer;
}

XP_R_UNUSED static void xp_r_cost_leave(xp_r_verdict *verdict, double outer, double penalty) {
	const double inner = verdict->cost + penalty;
	verdict->cost = outer > inner ? outer : inner;
}

XP_R_UNUSED static int xp_r_not_kind(xp_r_verdict *verdict, SEXP x, const char *arg, const char *expected) {
	char what[160];
	snprintf(what, sizeof what, "must be %s, not %s", expected, Rf_type2char(TYPEOF(x)));
	return xp_r_reject(verdict, arg, what);
}

XP_R_UNUSED static int xp_r_single(SEXP x, xp_r_verdict *verdict, const char *arg) {
	if (Rf_xlength(x) != 1) {
		char what[96];
		snprintf(what, sizeof what, "must be a single value, not length %ld",
			 (long)Rf_xlength(x)); /* TODO(liv): realloc */
		return xp_r_reject(verdict, arg, what);
	}

	return 1;
}

XP_R_UNUSED static void xp_r_argument_error(const char *fn, const char *arg, const char *what) {
	char message[512];
	snprintf(message, sizeof message, "%s(): argument '%s' %s", fn, arg, what); /* TODO(liv): realloc */
	xp_r_stop(xp_r_condition("invalid_argument", message, ""));
}

XP_R_UNUSED static void xp_r_raise_verdict(const char *fn, const xp_r_verdict *verdict) {
	xp_r_argument_error(fn, verdict->path, verdict->what);
}

XP_R_UNUSED static void xp_r_result_error(const char *fn, const char *what) {
	char message[512];
	snprintf(message, sizeof message, "%s(): the result %s", fn, what); /* TODO(liv): realloc */
	xp_r_stop(xp_r_condition("invalid_argument", message, ""));
}

/* Callback owners can be destroyed by provider threads. Only an R entry
 * point may release the preserved closure. */
typedef struct xp_r_callback_state {
	SEXP function;
	pthread_t thread;
	size_t references;
	struct xp_r_callback_state *next;
} xp_r_callback_state;

static pthread_mutex_t xp_r_callback_lock = PTHREAD_MUTEX_INITIALIZER;
static xp_r_callback_state *xp_r_callback_pending;

XP_R_UNUSED static void xp_r_drain_callbacks(void) {
	pthread_mutex_lock(&xp_r_callback_lock);
	xp_r_callback_state *state = xp_r_callback_pending;
	xp_r_callback_pending = NULL;
	pthread_mutex_unlock(&xp_r_callback_lock);
	while (state != NULL) {
		xp_r_callback_state *next = state->next;
		R_ReleaseObject(state->function);
		free(state);
		state = next;
	}
}

XP_R_UNUSED static void xp_r_retain_callback(void *data) {
	xp_r_callback_state *state = (xp_r_callback_state *)data;
	pthread_mutex_lock(&xp_r_callback_lock);
	++state->references;
	pthread_mutex_unlock(&xp_r_callback_lock);
}

XP_R_UNUSED static void xp_r_release_callback(void *data) {
	xp_r_callback_state *state = (xp_r_callback_state *)data;
	pthread_mutex_lock(&xp_r_callback_lock);
	if (--state->references == 0) {
		state->next = xp_r_callback_pending;
		xp_r_callback_pending = state;
	}

	pthread_mutex_unlock(&xp_r_callback_lock);
}

XP_R_UNUSED static void xp_r_finalize_callback_argument(SEXP holder) {
	void *state = R_ExternalPtrAddr(holder);
	if (state != NULL) {
		R_ClearExternalPtr(holder);
		xp_r_release_callback(state);
	}

	xp_r_drain_callbacks();
}

XP_R_UNUSED static SEXP xp_r_prepare_callback_argument(SEXP function, const char *fn, const char *arg) {
	if (function == R_NilValue) {
		return R_NilValue;
	}

	if (!Rf_isFunction(function)) {
		xp_r_argument_error(fn, arg, "must be a function or NULL");
	}

	SEXP holder = PROTECT(R_MakeExternalPtr(NULL, R_NilValue, R_NilValue));
	R_RegisterCFinalizerEx(holder, xp_r_finalize_callback_argument, TRUE);
	R_PreserveObject(function);
	xp_r_callback_state *state = (xp_r_callback_state *)malloc(sizeof(*state));
	if (state == NULL) {
		R_ReleaseObject(function);
		Rf_error("xport: cannot allocate a callback");
	}

	*state = (xp_r_callback_state){function, pthread_self(), 1, NULL};
	R_SetExternalPtrAddr(holder, state);
	UNPROTECT(1);
	return holder;
}

XP_R_UNUSED static xp_callback xp_r_callback_argument(SEXP holder, xp_callback_fn call) {
	if (holder == R_NilValue) {
		return (xp_callback){NULL, NULL, NULL, NULL};
	}

	return (xp_callback){call, R_ExternalPtrAddr(holder), xp_r_retain_callback, xp_r_release_callback};
}

typedef struct xp_r_callback_call {
	xp_r_callback_state *state;
	const void *const *args;
	const void *value;
	xp_callback_sink sink;
	void *context;
	xp_error **error;
	xp_status status;
	SEXP (*body)(void *);
	int failed;
	char message[1024];
} xp_r_callback_call;

XP_R_UNUSED static SEXP xp_r_callback_error(SEXP condition, void *data) {
	xp_r_callback_call *call = (xp_r_callback_call *)data;
	call->failed = 1;
	SEXP describe = PROTECT(Rf_lang2(Rf_install("conditionMessage"), condition));
	SEXP message = PROTECT(Rf_eval(describe, R_BaseEnv));
	if (TYPEOF(message) == STRSXP && XLENGTH(message) > 0) {
		snprintf(call->message, sizeof call->message, "%s",
			 Rf_translateCharUTF8(STRING_ELT(message, 0))); /* TODO(liv): realloc */
	}

	UNPROTECT(2);
	return R_NilValue;
}

XP_R_UNUSED static SEXP xp_r_callback_catch(void *data) {
	xp_r_callback_call *call = (xp_r_callback_call *)data;
	return R_tryCatchError(call->body, call, xp_r_callback_error, call);
}

XP_R_UNUSED static void xp_r_callback_cleanup(void *data, Rboolean jump) {
	if (!jump) {
		return;
	}

	((xp_r_callback_call *)data)->failed = 1;
}

XP_R_UNUSED static void xp_r_callback_protected(void *data) {
	xp_r_callback_call *call = (xp_r_callback_call *)data;
	R_UnwindProtect(xp_r_callback_catch, call, xp_r_callback_cleanup, call, NULL);
}

XP_R_UNUSED static xp_status xp_r_run_callback_body(xp_r_callback_call *call) {
	if (call->error != NULL) {
		*call->error = NULL;
	}

	if (!R_ToplevelExec(xp_r_callback_protected, call) || call->failed) {
		if (call->error != NULL) {
			xp_error_free(*call->error);
			*call->error =
			    xp_error_new(XP_ERR_EXCEPTION, call->message[0] ? call->message : R_curErrorBuf(), "", "");
		}

		return XP_ERR_EXCEPTION;
	}

	return call->status;
}

XP_R_UNUSED static xp_status xp_r_call_callback(void *data, const void *const *args, xp_callback_sink sink,
						void *context, xp_error **error, SEXP (*body)(void *)) {
	xp_r_callback_state *state = (xp_r_callback_state *)data;
	if (!pthread_equal(state->thread, pthread_self())) {
		if (error != NULL) {
			*error = xp_error_new(XP_ERR_UNSUPPORTED, "R callback called from a foreign thread", "", "");
		}

		return XP_ERR_UNSUPPORTED;
	}

	xp_r_callback_call call = {
	    .state = state, .args = args, .sink = sink, .context = context, .error = error, .body = body};

	return xp_r_run_callback_body(&call);
}

XP_R_UNUSED static xp_status xp_r_receive_callback_result(void *context, const void *value, xp_error **error,
							  SEXP (*body)(void *)) {
	xp_r_callback_call call = {.value = value, .context = context, .error = error, .body = body};
	return xp_r_run_callback_body(&call);
}

/* Prepare the finalizer before entering the export shim, then move the returned
 * reference into it without any intervening R allocation. */
XP_R_UNUSED static void xp_r_finalize_callback_result(SEXP holder) {
	xp_callback *slot = (xp_callback *)R_ExternalPtrAddr(holder);
	if (slot != NULL) {
		R_ClearExternalPtr(holder);
		if (slot->release != NULL) {
			slot->release(slot->userdata);
		}

		free(slot);
	}

	xp_r_drain_callbacks();
}

XP_R_UNUSED static SEXP xp_r_prepare_callback_result(SEXP tag) {
	SEXP holder = PROTECT(R_MakeExternalPtr(NULL, tag, R_NilValue));
	R_RegisterCFinalizerEx(holder, xp_r_finalize_callback_result, TRUE);
	xp_callback *slot = (xp_callback *)calloc(1, sizeof(*slot));
	if (slot == NULL) {
		Rf_error("xport: cannot allocate a callback result");
	}

	R_SetExternalPtrAddr(holder, slot);
	UNPROTECT(1);
	return holder;
}

XP_R_UNUSED static xp_callback *xp_r_callback_result(SEXP holder, SEXP tag) {
	if (TYPEOF(holder) != EXTPTRSXP || R_ExternalPtrTag(holder) != tag || R_ExternalPtrAddr(holder) == NULL) {
		Rf_error("xport: invalid callback handle");
	}

	return (xp_callback *)R_ExternalPtrAddr(holder);
}

typedef struct xp_r_collection {
	void *data;
	size_t size;
} xp_r_collection;

XP_R_UNUSED static void *xp_r_collection_buffer(void *data, size_t size) {
	xp_r_collection *buffer = (xp_r_collection *)R_alloc(1, sizeof(*buffer));
	buffer->data = data;
	buffer->size = size;
	return buffer;
}

XP_R_UNUSED static xp_status xp_r_collection_size(void *ctx, size_t *out, xp_error **err) {
	if (err != NULL) {
		*err = NULL;
	}

	if (out == NULL) {
		return XP_ERR_INVALID_ARGUMENT;
	}

	*out = ((const xp_r_collection *)ctx)->size;
	return XP_OK;
}

XP_R_UNUSED static xp_status xp_r_collection_get(void *ctx, size_t i, void *out, xp_error **err, size_t width) {
	const xp_r_collection *buffer = (const xp_r_collection *)ctx;
	if (err != NULL) {
		*err = NULL;
	}

	if (out == NULL || i >= buffer->size) {
		return XP_ERR_INVALID_ARGUMENT;
	}

	memcpy(out, (const unsigned char *)buffer->data + i * width, width);
	return XP_OK;
}

XP_R_UNUSED static int xp_r_try_length(SEXP x, int kind, R_xlen_t *out, xp_r_verdict *verdict, const char *arg) {
	const int actual = TYPEOF(x);
	const int numeric = kind == INTSXP || kind == REALSXP || kind == LGLSXP;
	if ((numeric ? (actual != INTSXP && actual != REALSXP && actual != LGLSXP) : actual != kind) ||
	    Rf_getAttrib(x, R_DimSymbol) != R_NilValue) {
		return xp_r_reject(verdict, arg, "must be a vector of the declared element type");
	}

	*out = XLENGTH(x);
	return 1;
}

typedef struct xp_r_array_storage {
	size_t shape;
	ptrdiff_t stride;
	int borrow;
} xp_r_array_storage;

XP_R_UNUSED static xp_array xp_r_collection_array(const void *data, size_t size, xp_dtype dtype,
						  xp_r_array_storage *storage) {
	if (storage == NULL) {
		storage = (xp_r_array_storage *)R_alloc(1, sizeof(*storage));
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

XP_R_UNUSED static R_xlen_t xp_r_result_length(size_t size, const char *fn) {
	if (size > R_XLEN_T_MAX) {
		xp_r_result_error(fn, "is too large for an R vector");
	}

	return (R_xlen_t)size;
}

XP_R_UNUSED static size_t xp_r_array_size(xp_array array, xp_dtype dtype, const char *fn) {
	if (array.rank != 1 || array.dtype != dtype || array.shape == NULL || array.strides == NULL) {
		xp_r_result_error(fn, "has an invalid array descriptor");
	}

	return array.shape[0];
}

XP_R_UNUSED static void xp_r_array_get(xp_array array, size_t i, void *out, size_t width, const char *fn) {
	size_t index = 0;
	if (array.data == NULL || !xp_array_index(&array, i, &index) || index > (SIZE_MAX - width) / width) {
		xp_r_result_error(fn, "has an array index outside its backing buffer");
	}

	memcpy(out, (const unsigned char *)array.data + index * width, width);
}

XP_R_UNUSED static int xp_r_copy_dense_array(xp_array array, void *out, size_t width) {
	const void *data = xp_array_dense_data(&array, width);
	if (data == NULL) {
		return 0;
	}

	memcpy(out, data, array.shape[0] * width);
	return 1;
}

/* A numeric result the export shim left in a buffer of its own, given to R without another copy. The buffer
 * belongs to this vector alone, so R may write into it unless the array is marked read-only. */
typedef struct xp_r_snapshot {
	xp_array array;
	xp_release release;
} xp_r_snapshot;

static R_altrep_class_t xp_r_real_snapshot_class;
static R_altrep_class_t xp_r_integer_snapshot_class;

static void xp_r_finalize_snapshot(SEXP x) {
	xp_r_snapshot *snapshot = (xp_r_snapshot *)R_ExternalPtrAddr(x);
	R_ClearExternalPtr(x);
	if (snapshot != NULL) {
		if (snapshot->release.fn != NULL) {
			snapshot->release.fn(snapshot->release.ctx);
		}

		free(snapshot);
	}
}

XP_R_UNUSED static SEXP xp_r_prepare_snapshot(SEXP parent) {
	SEXP handle = PROTECT(R_MakeExternalPtr(NULL, R_NilValue, parent));
	R_RegisterCFinalizerEx(handle, xp_r_finalize_snapshot, TRUE);
	xp_r_snapshot *snapshot = (xp_r_snapshot *)calloc(1, sizeof(*snapshot));
	if (snapshot == NULL) {
		Rf_error("cannot allocate collection snapshot");
	}

	R_SetExternalPtrAddr(handle, snapshot);
	UNPROTECT(1);
	return handle;
}

static xp_array xp_r_snapshot_array(SEXP x) { return ((xp_r_snapshot *)R_ExternalPtrAddr(R_altrep_data1(x)))->array; }

static size_t xp_r_snapshot_width(SEXP x) { return TYPEOF(x) == REALSXP ? sizeof(double) : sizeof(int); }

static R_xlen_t xp_r_snapshot_length(SEXP x) { return (R_xlen_t)xp_r_snapshot_array(x).shape[0]; }

static void *xp_r_snapshot_values(SEXP vector) {
	return TYPEOF(vector) == REALSXP ? (void *)REAL(vector) : (void *)INTEGER(vector);
}

/* The shared buffer, or NULL if R cannot read it in place. */
static void *xp_r_snapshot_buffer(SEXP x) {
	const xp_array array = xp_r_snapshot_array(x);
	const size_t width = xp_r_snapshot_width(x);
	const void *data = xp_array_dense_data(&array, width);
	return (uintptr_t)data % width == 0 ? (void *)data : NULL;
}

static double xp_r_snapshot_real_elt(SEXP x, R_xlen_t i) {
	SEXP materialized = R_altrep_data2(x);
	if (materialized != R_NilValue) {
		return REAL_ELT(materialized, i);
	}

	double out;
	xp_r_array_get(xp_r_snapshot_array(x), (size_t)i, &out, sizeof(out), "collection view");
	return out;
}

static int xp_r_snapshot_integer_elt(SEXP x, R_xlen_t i) {
	SEXP materialized = R_altrep_data2(x);
	if (materialized != R_NilValue) {
		return INTEGER_ELT(materialized, i);
	}

	int out;
	xp_r_array_get(xp_r_snapshot_array(x), (size_t)i, &out, sizeof(out), "collection view");
	return out;
}

static const void *xp_r_snapshot_dataptr_or_null(SEXP x) {
	SEXP materialized = R_altrep_data2(x);
	return materialized != R_NilValue ? xp_r_snapshot_values(materialized) : xp_r_snapshot_buffer(x);
}

static SEXP xp_r_snapshot_copy(SEXP x) {
	const R_xlen_t size = xp_r_snapshot_length(x);
	SEXP copy = PROTECT(Rf_allocVector(TYPEOF(x), size));
	for (R_xlen_t i = 0; i < size; ++i) {
		if (TYPEOF(x) == REALSXP) {
			REAL(copy)[i] = xp_r_snapshot_real_elt(x, i);
		} else {
			INTEGER(copy)[i] = xp_r_snapshot_integer_elt(x, i);
		}
	}

	UNPROTECT(1);
	return copy;
}

static void *xp_r_snapshot_dataptr(SEXP x, Rboolean writable) {
	if (R_altrep_data2(x) == R_NilValue) {
		void *buffer = xp_r_snapshot_buffer(x);
		if (buffer != NULL && (!writable || (xp_r_snapshot_array(x).flags & XP_ARRAY_READONLY) == 0)) {
			return buffer;
		}

		R_set_altrep_data2(x, xp_r_snapshot_copy(x));
	}

	return xp_r_snapshot_values(R_altrep_data2(x));
}

static SEXP xp_r_snapshot_duplicate(SEXP x, Rboolean deep) {
	(void)deep;
	SEXP copy = PROTECT(xp_r_snapshot_copy(x));
	DUPLICATE_ATTRIB(copy, x);
	UNPROTECT(1);
	return copy;
}

static void xp_r_set_snapshot_methods(R_altrep_class_t cls) {
	R_set_altrep_Length_method(cls, xp_r_snapshot_length);
	R_set_altrep_Duplicate_method(cls, xp_r_snapshot_duplicate);
	R_set_altvec_Dataptr_method(cls, xp_r_snapshot_dataptr);
	R_set_altvec_Dataptr_or_null_method(cls, xp_r_snapshot_dataptr_or_null);
}

XP_R_UNUSED static void xp_r_register_snapshots(const char *library, DllInfo *dll) {
	xp_r_real_snapshot_class = R_make_altreal_class("collection_snapshot", library, dll);
	xp_r_set_snapshot_methods(xp_r_real_snapshot_class);
	R_set_altreal_Elt_method(xp_r_real_snapshot_class, xp_r_snapshot_real_elt);
	xp_r_integer_snapshot_class = R_make_altinteger_class("integer_collection_snapshot", library, dll);
	xp_r_set_snapshot_methods(xp_r_integer_snapshot_class);
	R_set_altinteger_Elt_method(xp_r_integer_snapshot_class, xp_r_snapshot_integer_elt);
}

XP_R_UNUSED static SEXP xp_r_new_snapshot(SEXP handle, xp_array array, xp_release release, const char *fn) {
	xp_r_snapshot *snapshot = (xp_r_snapshot *)R_ExternalPtrAddr(handle);
	snapshot->array = array;
	snapshot->release = release;
	const size_t size = xp_r_array_size(array, array.dtype == XP_F64 ? XP_F64 : XP_I32, fn);
	xp_r_result_length(size, fn);
	if (array.dtype == XP_I32) {
		/* R reads the smallest int as NA, so it cannot pass through. */
		for (size_t i = 0; i < size; ++i) {
			int value;
			xp_r_array_get(array, i, &value, sizeof(value), fn);
			if (value == INT_MIN) {
				xp_r_result_error(fn, "contains an integer outside R's exact range");
			}
		}
	}

	return R_new_altrep(array.dtype == XP_F64 ? xp_r_real_snapshot_class : xp_r_integer_snapshot_class, handle,
			    R_NilValue);
}

/* Takes over a call's release, so its arrays live as long as any vector made from them. */
XP_R_UNUSED static SEXP xp_r_take_release(xp_release *release) {
	SEXP owner = xp_r_prepare_snapshot(R_NilValue);
	((xp_r_snapshot *)R_ExternalPtrAddr(owner))->release = *release;
	release->fn = NULL;
	return owner;
}

XP_R_UNUSED static SEXP xp_r_share_snapshot(SEXP owner, xp_array array, const char *fn) {
	SEXP handle = PROTECT(xp_r_prepare_snapshot(owner));
	const xp_release none = {NULL, NULL};
	SEXP result = xp_r_new_snapshot(handle, array, none, fn);
	UNPROTECT(1);
	return result;
}

XP_R_UNUSED static size_t xp_r_accessor_size(xp_accessor accessor, const char *fn) {
	if (accessor.size == NULL || accessor.get == NULL) {
		xp_r_result_error(fn, "has an invalid accessor descriptor");
	}

	size_t size = 0;
	xp_error *err = NULL;
	const xp_status status = accessor.size(accessor.ctx, &size, &err);
	if (status != XP_OK) {
		xp_r_raise_export_error(fn, status, err);
	}

	xp_error_free(err);
	return size;
}

XP_R_UNUSED static void xp_r_accessor_get(xp_accessor accessor, size_t i, void *out, const char *fn) {
	(void)fn;
	xp_error *err = NULL;
	const xp_status status = accessor.get(accessor.ctx, i, out, &err);
	if (status != XP_OK) {
		xp_r_raise_export_error(fn, status, err);
	}

	xp_error_free(err);
}

XP_R_UNUSED static void xp_r_copy_element(SEXP out, R_xlen_t i, SEXP source, R_xlen_t j) {
	switch (TYPEOF(source)) {
	case INTSXP:
		INTEGER(out)[i] = INTEGER_ELT(source, j);
		break;
	case REALSXP:
		REAL(out)[i] = REAL_ELT(source, j);
		break;
	case LGLSXP:
		LOGICAL(out)[i] = LOGICAL_ELT(source, j);
		break;
	case STRSXP:
		SET_STRING_ELT(out, i, STRING_ELT(source, j));
		break;
	}
}

XP_R_UNUSED static int xp_r_valid_rows(SEXP x, xp_r_verdict *verdict, const char *arg) {
	if (!Rf_isMatrix(x)) {
		return 1;
	}

	const int kind = TYPEOF(x);
	if (kind != INTSXP && kind != REALSXP && kind != LGLSXP && kind != STRSXP) {
		return xp_r_reject(verdict, arg, "must be an atomic matrix or a list of rows");
	}

	return 1;
}

XP_R_UNUSED static SEXP xp_r_matrix_rows(SEXP x) {
	if (!Rf_isMatrix(x)) {
		return x;
	}

	const int kind = TYPEOF(x);
	SEXP dim = Rf_getAttrib(x, R_DimSymbol);
	const int rows = INTEGER(dim)[0], cols = INTEGER(dim)[1];
	SEXP result = PROTECT(Rf_allocVector(VECSXP, rows));
	for (int i = 0; i < rows; ++i) {
		SEXP row = PROTECT(Rf_allocVector(kind, cols));
		for (int j = 0; j < cols; ++j) {
			xp_r_copy_element(row, j, x, i + (R_xlen_t)rows * j);
		}

		SET_VECTOR_ELT(result, i, row);
		UNPROTECT(1);
	}

	UNPROTECT(1);
	return result;
}

XP_R_UNUSED static SEXP xp_r_rows_matrix(SEXP x) {
	const R_xlen_t rows = XLENGTH(x);
	if (rows == 0 || rows > INT_MAX) {
		return x;
	}

	SEXP first = VECTOR_ELT(x, 0);
	const R_xlen_t cols = XLENGTH(first);
	if (cols > INT_MAX) {
		return x;
	}

	for (R_xlen_t i = 1; i < rows; ++i) {
		if (XLENGTH(VECTOR_ELT(x, i)) != cols) {
			return x;
		}
	}

	SEXP result = PROTECT(Rf_allocMatrix(TYPEOF(first), (int)rows, (int)cols));
	for (R_xlen_t i = 0; i < rows; ++i) {
		SEXP row = VECTOR_ELT(x, i);
		for (R_xlen_t j = 0; j < cols; ++j) {
			xp_r_copy_element(result, i + rows * j, row, j);
		}
	}

	UNPROTECT(1);
	return result;
}

XP_R_UNUSED static int xp_r_valid_utf8(const char *s, size_t len) {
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

XP_R_UNUSED static int xp_r_try_arg_str(SEXP x, xp_str *out, xp_r_verdict *verdict, const char *arg) {
	if (TYPEOF(x) != STRSXP) {
		return xp_r_not_kind(verdict, x, arg, "a string");
	}

	if (!xp_r_single(x, verdict, arg)) {
		return 0;
	}

	SEXP value = STRING_ELT(x, 0);
	if (value == NA_STRING) {
		return xp_r_reject(verdict, arg, "must not be NA");
	}

	const char *text = Rf_translateCharUTF8(value);
	const size_t len = strlen(text);
	if (!xp_r_valid_utf8(text, len)) {
		return xp_r_reject(verdict, arg, "must be valid UTF-8 text");
	}

	char *bytes = (char *)R_alloc(len + 1, 1);
	memcpy(bytes, text, len + 1);
	out->data = bytes;
	out->len = len;
	return 1;
}

XP_R_UNUSED static xp_str xp_r_arg_str(SEXP x, const char *fn, const char *arg) {
	xp_str out = {NULL, 0};
	xp_r_verdict verdict = {0};
	if (!xp_r_try_arg_str(x, &out, &verdict, arg)) {
		xp_r_raise_verdict(fn, &verdict);
	}

	return out;
}

XP_R_UNUSED static SEXP xp_r_ret_str(xp_str s, const char *fn) {
	if (s.len > INT_MAX) {
		xp_r_result_error(fn, "is too long for an R string");
	}

	if (s.len > 0 && (s.data == NULL || memchr(s.data, '\0', s.len) != NULL || !xp_r_valid_utf8(s.data, s.len))) {
		xp_r_result_error(fn, "must be valid UTF-8 text without embedded NUL bytes");
	}

	SEXP out = PROTECT(Rf_allocVector(STRSXP, 1));
	SET_STRING_ELT(out, 0, Rf_mkCharLenCE(s.len > 0 ? s.data : "", (int)s.len, CE_UTF8));
	UNPROTECT(1);
	return out;
}

XP_R_UNUSED static int xp_r_is_na_scalar(SEXP x) {
	if (Rf_xlength(x) != 1) {
		return 0;
	}

	switch (TYPEOF(x)) {
	case LGLSXP:
		return LOGICAL(x)[0] == NA_LOGICAL;
	case INTSXP:
		return INTEGER(x)[0] == NA_INTEGER;
	case REALSXP:
		return R_IsNA(REAL(x)[0]);
	case STRSXP:
		return STRING_ELT(x, 0) == NA_STRING;
	default:
		return 0;
	}
}

// R_IsNA is a call into R, so a block is only searched for NA once it is known to hold a NaN.
XP_R_UNUSED static int xp_r_any_na_real(const double *data, R_xlen_t count) {
	for (R_xlen_t start = 0; start < count; start += 512) {
		R_xlen_t end = count - start < 512 ? count : start + 512;
		int has_nan = 0;
		for (R_xlen_t i = start; i < end; ++i) {
			has_nan |= data[i] != data[i];
		}

		for (R_xlen_t i = start; has_nan && i < end; ++i) {
			if (R_IsNA(data[i])) {
				return 1;
			}
		}
	}

	return 0;
}

XP_R_UNUSED static int xp_r_list(SEXP x, R_xlen_t n, xp_r_verdict *verdict, const char *arg) {
	if (TYPEOF(x) != VECSXP) {
		return xp_r_not_kind(verdict, x, arg, "a list");
	}

	if (XLENGTH(x) != n) {
		char what[96];
		snprintf(what, sizeof what, "must be a list of %ld elements, not %ld", (long)n,
			 (long)XLENGTH(x)); /* TODO(liv): realloc */
		return xp_r_reject(verdict, arg, what);
	}

	return 1;
}

XP_R_UNUSED static void xp_r_check_list(SEXP x, R_xlen_t n, const char *fn, const char *arg) {
	xp_r_verdict verdict = {0};
	if (!xp_r_list(x, n, &verdict, arg)) {
		xp_r_raise_verdict(fn, &verdict);
	}
}

XP_R_UNUSED static int xp_r_try_field(SEXP x, const char *name, SEXP *out, xp_r_verdict *verdict, const char *arg) {
	SEXP names = Rf_getAttrib(x, R_NamesSymbol);
	if (TYPEOF(names) == STRSXP) {
		for (R_xlen_t i = 0; i < XLENGTH(names); i++) {
			if (STRING_ELT(names, i) != NA_STRING && strcmp(CHAR(STRING_ELT(names, i)), name) == 0) {
				*out = VECTOR_ELT(x, i);
				return 1;
			}
		}
	}

	char what[192];
	snprintf(what, sizeof what, "must have a field named '%s'", name);
	return xp_r_reject(verdict, arg, what);
}

XP_R_UNUSED static SEXP xp_r_field(SEXP x, const char *name, const char *fn, const char *arg) {
	xp_r_verdict verdict = {0};
	SEXP out = R_NilValue;
	if (!xp_r_try_field(x, name, &out, &verdict, arg)) {
		xp_r_raise_verdict(fn, &verdict);
	}

	return out;
}

XP_R_UNUSED static SEXP xp_r_alloc_list(R_xlen_t n, const char *const *names) {
	SEXP out = PROTECT(Rf_allocVector(VECSXP, n));
	if (names != NULL) {
		SEXP attr = PROTECT(Rf_allocVector(STRSXP, n));
		for (R_xlen_t i = 0; i < n; i++) {
			SET_STRING_ELT(attr, i, Rf_mkChar(names[i]));
		}

		Rf_setAttrib(out, R_NamesSymbol, attr);
		UNPROTECT(1);
	}

	UNPROTECT(1);
	return out;
}

typedef struct xp_r_enumerator {
	const char *name;
	int64_t value;
} xp_r_enumerator;

XP_R_UNUSED static int xp_r_try_enum(SEXP x, const xp_r_enumerator *table, size_t n, int64_t *out,
				     xp_r_verdict *verdict, const char *arg) {
	xp_str s = {NULL, 0};
	if (!xp_r_try_arg_str(x, &s, verdict, arg)) {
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
	for (size_t i = 0; i < n && used < sizeof what; i++) { // TODO(liv): realloc
		used += (size_t)snprintf(what + used, sizeof what - used, " '%s'", table[i].name);
	}

	return xp_r_reject(verdict, arg, what);
}

XP_R_UNUSED static SEXP xp_r_ret_enum(int64_t v, const xp_r_enumerator *table, size_t n, const char *fn) {
	for (size_t i = 0; i < n; i++) {
		if (table[i].value == v) {
			if (v < -9007199254740992LL || v > 9007199254740992LL) {
				xp_r_result_error(fn, "has an enum value outside the range R represents exactly");
			}

			SEXP out = PROTECT(Rf_ScalarString(Rf_mkCharCE(table[i].name, CE_UTF8)));
			SEXP value =
			    PROTECT(v > INT_MIN && v <= INT_MAX ? Rf_ScalarInteger((int)v) : Rf_ScalarReal((double)v));
			Rf_setAttrib(out, Rf_install("value"), value);
			UNPROTECT(2);
			return out;
		}
	}

	char what[96];
	snprintf(what, sizeof what, "is the enum value %lld, which has no name", (long long)v); // TODO(liv): realloc
	xp_r_result_error(fn, what);
	return R_NilValue; /* not reached */
}

XP_R_UNUSED static void xp_r_mark_read_only(SEXP handle) {
	SEXP read_only = PROTECT(Rf_ScalarLogical(1));
	Rf_setAttrib(handle, Rf_install("xport_read_only"), read_only);
	UNPROTECT(1);
}

XP_R_UNUSED static SEXP xp_r_prepare_handle(const xp_type_info *type, SEXP keep_alive, R_CFinalizer_t finalizer) {
	PROTECT(keep_alive);
	SEXP tag = PROTECT(R_MakeExternalPtr((void *)type, R_NilValue, R_NilValue));
	SEXP out = PROTECT(R_MakeExternalPtr(NULL, tag, keep_alive));
	R_RegisterCFinalizerEx(out, finalizer, TRUE);
	if (TYPEOF(keep_alive) == EXTPTRSXP && Rf_getAttrib(keep_alive, Rf_install("xport_read_only")) != R_NilValue) {
		xp_r_mark_read_only(out);
	}

	UNPROTECT(3);
	return out;
}

typedef struct xp_r_borrowed_result {
	SEXP holder;
	SEXP *parents;
	size_t nparents;
} xp_r_borrowed_result;

XP_R_UNUSED static SEXP xp_r_retain_callback_handle_with_parent(xp_callback_handle value, const xp_type_info *type,
								R_CFinalizer_t finalizer, SEXP parent) {
	if (value.value.ptr == NULL) {
		return R_NilValue;
	}

	if (value.value.type != type || value.retain == NULL) {
		xp_r_result_error("callback", "has an invalid borrowed handle");
	}

	SEXP out = PROTECT(xp_r_prepare_handle(type, parent, finalizer));
	if (!value.writable) {
		xp_r_mark_read_only(out);
	}

	xp_handle handle = {NULL, NULL};
	xp_error *err = NULL;
	xp_status status = value.retain(value.value, &handle, &err);
	if (status != XP_OK) {
		xp_r_raise_export_error(NULL, status, err);
	}

	R_SetExternalPtrAddr(out, handle.ptr);
	UNPROTECT(1);
	return out;
}

XP_R_UNUSED static SEXP xp_r_retain_callback_handle(xp_callback_handle value, const xp_type_info *type,
						    R_CFinalizer_t finalizer) {
	return xp_r_retain_callback_handle_with_parent(value, type, finalizer, R_NilValue);
}

XP_R_UNUSED static int xp_r_try_handle(SEXP x, xp_handle *out, xp_r_verdict *verdict, const char *arg) {
	xp_handle h = {NULL, NULL};
	if (x != R_NilValue) {
		if (TYPEOF(x) != EXTPTRSXP || TYPEOF(R_ExternalPtrTag(x)) != EXTPTRSXP) {
			return xp_r_not_kind(verdict, x, arg, "an object of a class from this package");
		}

		h.ptr = R_ExternalPtrAddr(x);
		h.type = (const xp_type_info *)R_ExternalPtrAddr(R_ExternalPtrTag(x));
	}

	*out = h;
	return 1;
}

XP_R_UNUSED static xp_handle xp_r_arg_handle(SEXP x, const char *fn, const char *arg) {
	xp_handle h = {NULL, NULL};
	xp_r_verdict verdict = {0};
	if (!xp_r_try_handle(x, &h, &verdict, arg)) {
		xp_r_raise_verdict(fn, &verdict);
	}

	return h;
}

typedef struct xp_r_distance {
	const xp_type_info *type;
	int distance;
} xp_r_distance;

XP_R_UNUSED static SEXP xp_r_score_handle(SEXP x, const xp_r_distance *derived) {
	if (TYPEOF(x) != EXTPTRSXP || TYPEOF(R_ExternalPtrTag(x)) != EXTPTRSXP) {
		return Rf_ScalarReal(R_PosInf);
	}

	const xp_type_info *type = (const xp_type_info *)R_ExternalPtrAddr(R_ExternalPtrTag(x));
	for (; derived->type != NULL; ++derived) {
		if (derived->type == type) {
			return Rf_ScalarReal(derived->distance);
		}
	}

	return Rf_ScalarReal(R_PosInf);
}

XP_R_UNUSED static void xp_r_release_handle(SEXP x, const xp_type_info *type,
					    xp_status (*release)(xp_handle, xp_error **), int explicit) {
	if (x == R_NilValue || (TYPEOF(x) == EXTPTRSXP && R_ExternalPtrAddr(x) == NULL)) {
		return;
	}

	if (TYPEOF(x) != EXTPTRSXP || TYPEOF(R_ExternalPtrTag(x)) != EXTPTRSXP ||
	    R_ExternalPtrAddr(R_ExternalPtrTag(x)) != type) {
		if (explicit) {
			xp_r_stop(xp_r_condition("wrong_type", "cannot release a handle of a different class", ""));
		}

		return;
	}

	xp_handle h = {R_ExternalPtrAddr(x), type};
	R_ClearExternalPtr(x);
	R_SetExternalPtrProtected(x, R_NilValue);
	xp_error *err = NULL;
	(void)release(h, &err);
	xp_error_free(err);
}

typedef struct xp_r_conversion {
	SEXP (*convert)(void *);
	void *data;
	xp_release *release;
} xp_r_conversion;

XP_R_UNUSED static SEXP xp_r_run_conversion(void *p) {
	xp_r_conversion *c = (xp_r_conversion *)p;
	return c->convert(c->data);
}

XP_R_UNUSED static void xp_r_run_release(void *p) {
	xp_r_conversion *c = (xp_r_conversion *)p;
	if (c->release->fn != NULL) {
		c->release->fn(c->release->ctx);
	}
}

XP_R_UNUSED static SEXP xp_r_convert_then_release(SEXP (*convert)(void *), void *data, xp_release *release) {
	xp_r_conversion c = {convert, data, release};
	return R_ExecWithCleanup(xp_r_run_conversion, &c, xp_r_run_release, &c);
}

#endif
