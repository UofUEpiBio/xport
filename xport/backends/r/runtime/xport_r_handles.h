/* clang-format Language: C */

#ifndef XPORT_R_HANDLES_H
#define XPORT_R_HANDLES_H

#include "xport_r_base.h"
#include "xport_r_errors.h"
#include "xport_r_values.h"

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

#endif
