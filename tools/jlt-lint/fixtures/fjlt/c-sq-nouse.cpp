// expect: admitted
// finding: no call at a literal that the second represents
namespace n { constexpr unsigned long f(unsigned long x) { return x; } constexpr int f(int x) { return x; } static_assert(n::f(3ul) == 3ul); }
