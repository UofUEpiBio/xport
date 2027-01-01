/* clang-format Language: C */

#ifndef XPORT_R_CALLBACKS_H
#define XPORT_R_CALLBACKS_H

#include "xport_r_base.h"
#include "xport_r_errors.h"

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
	int raised_error;
	char message[1024];
} xp_r_callback_call;

/* An R jump out of a callback, held while the provider's frames unwind and resumed at the entry point. */
static SEXP xp_r_held_jump;
static int xp_r_held_error;

XP_R_UNUSED static void xp_r_drop_jump(void) {
	if (xp_r_held_jump != NULL) {
		R_ReleaseObject(xp_r_held_jump);
		xp_r_held_jump = NULL;
	}
}

/* The provider may recover from an R error, but not from an interrupt or a restart. */
XP_R_UNUSED static void xp_r_settle_callbacks(xp_status status, xp_error *err) {
	xp_r_drain_callbacks();
	if (xp_r_held_jump == NULL) {
		return;
	}

	if (xp_r_held_error && status != XP_ERR_CALLBACK) {
		xp_r_drop_jump();
		return;
	}

	xp_error_free(err);
	SEXP jump = xp_r_held_jump;
	xp_r_drop_jump();
	R_ContinueUnwind(jump);
}

/* A calling handler: it reads the message and declines, so the condition carries on to R's handlers. */
XP_R_UNUSED static SEXP xp_r_callback_note(SEXP condition, void *data) {
	xp_r_callback_call *call = (xp_r_callback_call *)data;
	call->raised_error = 1;
	SEXP describe = PROTECT(Rf_lang2(Rf_install("conditionMessage"), condition));
	SEXP message = PROTECT(Rf_eval(describe, R_BaseEnv));
	if (TYPEOF(message) == STRSXP && XLENGTH(message) > 0) {
		snprintf(call->message, sizeof call->message, "%s",
			 Rf_translateCharUTF8(STRING_ELT(message, 0))); /* TODO(liv): realloc */
	}

	UNPROTECT(2);
	return R_NilValue;
}

XP_R_UNUSED static SEXP xp_r_callback_guarded(void *data) {
	xp_r_callback_call *call = (xp_r_callback_call *)data;
	return R_withCallingErrorHandler(call->body, call, xp_r_callback_note, call);
}

XP_R_UNUSED static void xp_r_callback_cleanup(void *landing, Rboolean jump) {
	if (jump) {
		longjmp(*(jmp_buf *)landing, 1);
	}
}

XP_R_UNUSED static xp_status xp_r_run_callback_body(xp_r_callback_call *call) {
	if (call->error != NULL) {
		*call->error = NULL;
	}

	/* Entry points the callback calls settle their own jumps, not the one already held. */
	SEXP outer = xp_r_held_jump;
	const int outer_error = xp_r_held_error;
	xp_r_held_jump = NULL;

	SEXP token = PROTECT(R_MakeUnwindCont());
	jmp_buf landing;
	if (setjmp(landing)) {
		R_PreserveObject(token);
		if (outer != NULL) {
			R_ReleaseObject(outer);
		}

		xp_r_held_jump = token;
		xp_r_held_error = call->raised_error;
		UNPROTECT(1);
		if (call->error != NULL) {
			*call->error =
			    xp_error_new(XP_ERR_CALLBACK,
					 call->raised_error ? call->message : "the R callback did not return", "", "");
		}

		return XP_ERR_CALLBACK;
	}

	R_UnwindProtect(xp_r_callback_guarded, call, xp_r_callback_cleanup, &landing, token);
	UNPROTECT(1);
	xp_r_held_jump = outer;
	xp_r_held_error = outer_error;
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

#endif
