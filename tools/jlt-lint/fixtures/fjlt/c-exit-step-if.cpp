// expect: refused
// finding: as the step of a loop with an exit
// With an exit the step is x = s; only (the reading makes it x = c ? s : x).
namespace n { constexpr unsigned long f(unsigned long x, unsigned long n, bool b) { for (unsigned long i = 0; i < n && x != 0u; ++i) if (b) x = x - 1u; else x = x - 2u; return x; } }
