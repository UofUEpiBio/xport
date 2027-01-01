/* clang-format Language: C */

#ifndef XPORT_R_ERRORS_H
#define XPORT_R_ERRORS_H

#include "xport_r_base.h"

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
	case XP_ERR_CALLBACK:
		return "callback";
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

XP_R_UNUSED static void xp_r_argument_error(const char *fn, const char *arg, const char *what) {
	char message[512];
	snprintf(message, sizeof message, "%s(): argument '%s' %s", fn, arg, what); /* TODO(liv): realloc */
	xp_r_stop(xp_r_condition("invalid_argument", message, ""));
}

XP_R_UNUSED static void xp_r_result_error(const char *fn, const char *what) {
	char message[512];
	snprintf(message, sizeof message, "%s(): the result %s", fn, what); /* TODO(liv): realloc */
	xp_r_stop(xp_r_condition("invalid_argument", message, ""));
}

#endif
