#include <core.p4>

// `>>` binds tighter than `&`, `^` and `|`, as `<<` does
const bool and = static_assert(8w6 & 8w12 >> 1 == 8w6, "8w6 & (8w12 >> 1)");
const bool xor = static_assert(8w6 ^ 8w12 >> 1 == 8w0, "8w6 ^ (8w12 >> 1)");
const bool or = static_assert(8w1 | 8w12 >> 1 == 8w7, "8w1 | (8w12 >> 1)");

// Shifts associate to the left, and bind looser than `+`
const bool shr_shr = static_assert(64 >> 2 >> 2 == 4, "(64 >> 2) >> 2");
const bool shl_shr = static_assert(1 << 4 >> 2 == 4, "(1 << 4) >> 2");
const bool shr_add = static_assert(16 >> 1 + 1 == 4, "16 >> (1 + 1)");

// `>>` binds tighter than the relational operators
control c(in bit<8> a, in bit<8> d, out bool lt, out bool le, out bool gt, out bool ge) {
    apply {
        lt = a < d >> 2;
        le = a <= d >> 2;
        gt = a > d >> 2;
        ge = a >= d >> 2;
    }
}