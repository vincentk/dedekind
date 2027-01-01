// expect: admitted
// finding: agrees at the literals used: n::f(3)
namespace n { constexpr unsigned long f(unsigned long x) { return x; } constexpr int f(int x) { return x; } static_assert(n::f(3) == 3); static_assert(n::f(3ul) == 3ul); }
