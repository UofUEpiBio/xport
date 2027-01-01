#include "xp_toy.h"

static int32_t returned;

static xp_status
keep(void *context, const void *value, xp_error **error)
{
	(void)error;
	*(double *)context = *(const double *)value;
	return XP_OK;
}

static xp_status
call(xp_callback f, double x, double *out, xp_error **err)
{
	const void *args[] = { &x };
	const xp_status status = f.fn(f.userdata, args, keep, out, err);
	returned++;
	return status;
}

xp_status
s_apply(xp_callback f, double x, double *out, xp_error **err)
{
	return call(f, x, out, err);
}

/* What a destructor does: call back while the first failure is still on its way out. */
xp_status
s_apply_then(xp_callback f, xp_callback then, double x, double *out, xp_error **err)
{
	const xp_status status = call(f, x, out, err);
	double ignored = 0;
	xp_error *other = NULL;
	call(then, x, &ignored, &other);
	xp_error_free(other);
	return status;
}

/* What catch (...) does. */
xp_status
s_recover(xp_callback f, double x, double *out, xp_error **err)
{
	if (call(f, x, out, err) != XP_OK) {
		xp_error_free(*err);
		*err = NULL;
		*out = -1;
	}

	return XP_OK;
}

xp_status
s_echo(xp_callback f, xp_callback *out, xp_error **err)
{
	(void)err;
	f.retain(f.userdata);
	*out = f;
	return XP_OK;
}

xp_status
s_returned(int32_t *out, xp_error **err)
{
	(void)err;
	*out = returned;
	return XP_OK;
}
