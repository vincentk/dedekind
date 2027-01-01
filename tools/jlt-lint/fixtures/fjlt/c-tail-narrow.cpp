// expect: refused
// finding: narrows
// The result after the loop is typed as a return: unsigned long to unsigned
// narrows.
namespace n { constexpr unsigned f(unsigned long n) { unsigned long x = 0u; for (unsigned long i = 0; i < n; ++i) x = x + 1u; return x + 1u; } }
