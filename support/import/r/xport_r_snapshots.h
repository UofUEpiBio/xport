/* clang-format Language: C */

#ifndef XPORT_R_SNAPSHOTS_H
#define XPORT_R_SNAPSHOTS_H

#include "xport_r_arrays.h"
#include "xport_r_base.h"
#include "xport_r_errors.h"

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

#endif
