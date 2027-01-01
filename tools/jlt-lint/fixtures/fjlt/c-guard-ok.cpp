// expect: admitted
// a guarded remainder, in a choice and in a branch
namespace n { constexpr unsigned f(unsigned a, unsigned b) { return b == 0u ? a : a % b; } constexpr unsigned g(unsigned a, unsigned b) { if (b != 0u) return a / b; else return a; } static_assert(n::f(7u, 2u) == 1u && n::g(7u, 0u) == 7u); }
