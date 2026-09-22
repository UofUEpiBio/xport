/* Runs the header-only parts of the ABI: error construction and release, and a few layout facts. */
#include <stdio.h>
#include <string.h>

#include "xport_abi.h"

int
main(void)
{
	xp_error *e = xp_error_new(XP_ERR_EXCEPTION, "boom", "std::runtime_error");
	if (e == NULL || e->kind != XP_ERR_EXCEPTION || strcmp(e->message, "boom") != 0 ||
	    strcmp(e->type_name, "std::runtime_error") != 0) {
		fprintf(stderr, "xp_error_new broken\n");
		return 1;
	}
	xp_error_free(e);
	xp_error_free(NULL);

	e = xp_error_new(XP_ERR_UNSUPPORTED, NULL, NULL);
	if (e == NULL || e->message[0] != '\0' || e->type_name[0] != '\0') {
		fprintf(stderr, "null message must become empty\n");
		return 1;
	}
	xp_error_free(e);

	if (sizeof(xp_status) != 4 || sizeof(xp_str) != 2 * sizeof(void *)) {
		fprintf(stderr, "unexpected layout\n");
		return 1;
	}
	return 0;
}
