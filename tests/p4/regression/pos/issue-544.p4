#include <core.p4>

// A right shift of an unsized int rounds down
const bool odd = static_assert(-7 >> 1 == -4, "-7 >> 1");
const bool even = static_assert(-8 >> 1 == -4, "-8 >> 1");
const bool all = static_assert(-1 >> 10 == -1, "-1 >> 10");
const bool positive = static_assert(7 >> 1 == 3, "7 >> 1");
