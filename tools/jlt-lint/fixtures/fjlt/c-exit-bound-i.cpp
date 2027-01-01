// expect: refused
// finding: the bound names i
namespace n { constexpr unsigned long f(unsigned long x, unsigned long n) { for (unsigned long i = 0; i < n - i && x != 0u; ++i) x = x - 1u; return x; } }
