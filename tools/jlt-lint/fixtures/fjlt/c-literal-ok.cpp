// expect: admitted
// an int literal converted where it fits
namespace n { constexpr unsigned long f(unsigned long x) { return x + 1; } static_assert(n::f(1) == 2); }
