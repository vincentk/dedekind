// expect: admitted
// return x; after the loop is the loop's own form, unchanged, with the exit.
namespace n { constexpr unsigned long f(unsigned long y, unsigned long n) { unsigned long x = y; for (unsigned long i = 0; i < n && x != 0u; ++i) x = x - 1u; return x; } static_assert(n::f(2u, 3u) == 0u); }
