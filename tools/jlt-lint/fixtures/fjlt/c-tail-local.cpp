// expect: refused
// finding: names the local k
// The result after the loop names a local other than the variable of the loop.
namespace n { constexpr unsigned long f(unsigned long n) { unsigned long k = 2u; unsigned long x = 0u; for (unsigned long i = 0; i < n; ++i) x = x + 1u; return x + k; } }
