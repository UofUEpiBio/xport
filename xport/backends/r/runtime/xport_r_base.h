/* clang-format Language: C */

#ifndef XPORT_R_BASE_H
#define XPORT_R_BASE_H

#include <float.h>
#include <limits.h>
#include <math.h>
#include <pthread.h>
#include <setjmp.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include "xport_utf8.h"

#include <R.h>
#include <R_ext/Rdynload.h>
#include <Rinternals.h>
#include <Rversion.h>

#include <R_ext/Altrep.h>
#include <R_ext/Itermacros.h>

#include "xport_abi.h"
#include "xport_checks.h"

#if defined(__GNUC__)
#define XP_R_UNUSED __attribute__((unused))
#else
#define XP_R_UNUSED
#endif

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
