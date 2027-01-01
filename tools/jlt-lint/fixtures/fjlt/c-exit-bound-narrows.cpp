// expect: refused
// finding: narrows
// The bound is an int: the usual arithmetic conversions convert it to size_t,
// which narrows.
namespace n { constexpr unsigned long f(unsigned long x, int n) { for (unsigned long i = 0; i < n && x != 0u; ++i) x = x - 1u; return x; } }
