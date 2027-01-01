// expect: refused
// finding: nested loops
namespace n { constexpr unsigned f(unsigned x, unsigned long n) { unsigned y = x; for (unsigned long i = 0; i < n; ++i) y = y + 1u; for (unsigned long j = 0; j < n; ++j) y = y + 1u; return y; } }
