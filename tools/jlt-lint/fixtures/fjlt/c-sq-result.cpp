// expect: refused
// finding: is to a narrower type, and is not injective
namespace n { constexpr unsigned long f(int x) { return 1; } constexpr unsigned f(unsigned x) { return x; } static_assert(n::f(1u) == 1u); }
