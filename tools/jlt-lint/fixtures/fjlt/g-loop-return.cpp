// expect: refused
// finding: ReturnStmt in the body of a loop
namespace n { constexpr unsigned long f(unsigned long x, unsigned long n) { for (unsigned long i = 0; i < n; ++i) if (x == 0u) return x; else x = x - 1u; return x; } }
