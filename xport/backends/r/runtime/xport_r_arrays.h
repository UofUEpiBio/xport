/* clang-format Language: C */

#ifndef XPORT_R_ARRAYS_H
#define XPORT_R_ARRAYS_H

#include "xport_r_base.h"
#include "xport_r_errors.h"
#include "xport_r_values.h"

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
	if (kind == STRSXP) {
		(void)STRING_PTR_RO(x); /* the rows' strings are borrowed after the rows are gone */
	}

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

#endif
