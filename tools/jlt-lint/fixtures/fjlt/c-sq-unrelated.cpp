// expect: admitted
// neither definition is at int: no pair of row coherentSq, no obligation
namespace n { constexpr unsigned f(unsigned x) { return x; } constexpr unsigned long f(unsigned long x) { return x + 1ul; } static_assert(n::f(1u) == 1u); static_assert(n::f(1ul) == 2ul); }
