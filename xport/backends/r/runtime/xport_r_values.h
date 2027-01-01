/* clang-format Language: C */

#ifndef XPORT_R_VALUES_H
#define XPORT_R_VALUES_H

#include "xport_r_base.h"
#include "xport_r_errors.h"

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

XP_R_UNUSED static void xp_r_raise_verdict(const char *fn, const xp_r_verdict *verdict) {
	xp_r_argument_error(fn, verdict->path, verdict->what);
}

XP_R_UNUSED static int xp_r_try_arg_str(SEXP x, xp_str *out, xp_r_verdict *verdict, const char *arg) {
	if (TYPEOF(x) != STRSXP) {
		return xp_r_not_kind(verdict, x, arg, "a string");
	}

	if (!xp_r_single(x, verdict, arg)) {
		return 0;
	}

	/* [out] borrows the bytes, so the vector has to hold its string. A lazy vector may make one afresh on each
	 * read; asking for its data makes it keep them. */
	SEXP value = STRING_PTR_RO(x)[0];
	if (value == NA_STRING) {
		return xp_r_reject(verdict, arg, "must not be NA");
	}

	const char *text = NULL;
	size_t len = 0;
#if R_VERSION >= R_Version(4, 5, 0)
	if (Rf_charIsASCII(value)) {
		text = CHAR(value);
		len = (size_t)LENGTH(value);
	}
#endif
	if (text == NULL) {
		text = Rf_translateCharUTF8(value);
		len = strlen(text);
		if (XP_CHECK_UTF8_IN && !xp_utf8_valid(text, len)) {
			return xp_r_reject(verdict, arg, "must be valid UTF-8 text");
		}
	}

	out->data = text;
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

	if (s.len > 0 && (s.data == NULL || memchr(s.data, '\0', s.len) != NULL ||
			  (XP_CHECK_UTF8_OUT && !xp_utf8_valid(s.data, s.len)))) {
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

/* A data frame holding exactly the named columns, each a plain vector with one value per row. */
XP_R_UNUSED static int xp_r_try_table(SEXP x, const char *const *names, int width, R_xlen_t *rows,
				      xp_r_verdict *verdict, const char *arg) {
	if (TYPEOF(x) != VECSXP) {
		return xp_r_not_kind(verdict, x, arg, "a data frame");
	}

	for (int i = 0; i < width; i++) {
		SEXP column = R_NilValue;
		if (!xp_r_try_field(x, names[i], &column, verdict, arg)) {
			return 0;
		}

		if (Rf_getAttrib(column, R_DimSymbol) != R_NilValue) {
			return xp_r_reject(verdict, arg, "must not have matrix columns");
		}

		if (i == 0) {
			*rows = XLENGTH(column);
		} else if (XLENGTH(column) != *rows) {
			return xp_r_reject(verdict, arg, "must have columns of equal length");
		}
	}

	if (XLENGTH(x) != width) {
		char what[96];
		snprintf(what, sizeof what, "must have %d columns, not %ld", width, (long)XLENGTH(x));
		return xp_r_reject(verdict, arg, what);
	}

	return 1;
}

/* A factor would pass as its integer codes. */
XP_R_UNUSED static int xp_r_column_plain(SEXP column, xp_r_verdict *verdict, const char *arg) {
	if (Rf_isFactor(column)) {
		return xp_r_reject(verdict, arg, "must not be a factor");
	}

	return 1;
}

/* A factor column stands for its labels. */
XP_R_UNUSED static SEXP xp_r_column_text(SEXP column) {
	if (!Rf_isFactor(column)) {
		return column;
	}

	/* The labels are borrowed from the levels, which have to hold them. */
	(void)STRING_PTR_RO(Rf_getAttrib(column, R_LevelsSymbol));
	return Rf_asCharacterFactor(column);
}

XP_R_UNUSED static SEXP xp_r_alloc_table(size_t rows, int width, const char *const *names, const int *kinds,
					 const char *fn) {
	if (rows > INT_MAX) {
		xp_r_result_error(fn, "has too many rows for a data frame");
	}

	SEXP out = PROTECT(xp_r_alloc_list(width, names));
	for (int i = 0; i < width; i++) {
		SET_VECTOR_ELT(out, i, Rf_allocVector((SEXPTYPE)kinds[i], (R_xlen_t)rows));
	}

	/* The compact form of the row names 1, 2, ... */
	SEXP row_names = PROTECT(Rf_allocVector(INTSXP, 2));
	INTEGER(row_names)[0] = NA_INTEGER;
	INTEGER(row_names)[1] = -(int)rows;
	Rf_setAttrib(out, R_RowNamesSymbol, row_names);

	SEXP cls = PROTECT(Rf_mkString("data.frame"));
	Rf_setAttrib(out, R_ClassSymbol, cls);
	UNPROTECT(3);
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

#endif
