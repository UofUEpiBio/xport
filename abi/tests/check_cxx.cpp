// The ABI header must also be includable from C++ (the provider-side wrappers are C++).
#include "xport_abi.h"

static_assert(sizeof(xp_status) == 4);
static_assert(XP_OK == 0);
