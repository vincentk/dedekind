// expect: admitted
// The result after the loop: an expression over the variable of the loop and
// the parameters; the loop itself unchanged.
namespace n { constexpr unsigned long f(unsigned long y, unsigned long n) { unsigned long x = y; for (unsigned long i = 0; i < n; ++i) x = x + 1u; return x + y; } static_assert(n::f(2u, 3u) == 7u); }
