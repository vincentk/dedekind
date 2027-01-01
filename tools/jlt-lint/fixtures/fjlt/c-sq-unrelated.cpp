// expect: refused
// finding: at the call n::f(1u) the definition at 3:34 gives 1, and the one at 3:86 at the converted arguments gives 2, not 1
namespace n { constexpr unsigned f(unsigned x) { return x; } constexpr unsigned long f(unsigned long x) { return x + 1ul; } static_assert(n::f(1u) == 1u); static_assert(n::f(1ul) == 2ul); }
