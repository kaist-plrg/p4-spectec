#include <core.p4>

// Division and modulo on bit<W> are unsigned
const bool div = static_assert(8w200 / 8w2 == 8w100, "unsigned division");
const bool mod = static_assert(4w15 % 4w2 == 4w1, "unsigned modulo");

// An unsized shift amount of the width or more shifts everything out
const bool shr_unsized = static_assert(8w200 >> 128 == 8w0, "bit<8> >> 128");
const bool shl_unsized = static_assert(8w1 << 256 == 8w0, "bit<8> << 256");
const bool shl_signed = static_assert(8s1 << 256 == 8s0, "int<8> << 256");
const bool shr_signed = static_assert(-8s2 >> 4096 == -8s1, "int<8> >> 4096");

// A sized shift amount beyond 2048 shifts everything out
const bool shl_sized = static_assert(8w1 << 16w3000 == 8w0, "bit<8> << 16w3000");
