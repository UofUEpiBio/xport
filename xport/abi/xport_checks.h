/* clang-format Language: C */

#ifndef XPORT_CHECKS_H
#define XPORT_CHECKS_H

/* Each is 0 or 1 and may be set on its own with -D. XP_PETAL_METAL turns off every one that is not set.
 * Only checks whose absence cannot corrupt the shim's own memory belong here. */
#ifdef XP_PETAL_METAL
#define XP_CHECK_DEFAULT 0
#else
#define XP_CHECK_DEFAULT 1
#endif

#ifndef XP_CHECK_UTF8_IN
#define XP_CHECK_UTF8_IN XP_CHECK_DEFAULT
#endif

#ifndef XP_CHECK_UTF8_OUT
#define XP_CHECK_UTF8_OUT XP_CHECK_DEFAULT
#endif

#ifndef XP_CHECK_NA_IN_REALVEC
#define XP_CHECK_NA_IN_REALVEC XP_CHECK_DEFAULT
#endif

#ifndef XP_CHECK_CONTRACT_CONSTRAINTS
#define XP_CHECK_CONTRACT_CONSTRAINTS XP_CHECK_DEFAULT
#endif

#endif
