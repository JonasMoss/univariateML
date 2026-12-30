#pragma once

#define DOCTEST_CONFIG_IMPLEMENT_WITH_MAIN
#include "doctest.h"

// On Windows the doctest implementation includes windows.h. Its legacy
// memory model macros collide with identifiers in test and library code.
#ifdef near
#undef near
#endif
#ifdef far
#undef far
#endif
