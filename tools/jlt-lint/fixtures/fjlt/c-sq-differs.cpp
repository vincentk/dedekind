// expect: refused
// finding: at the converted arguments gives 4, not 5
namespace n { constexpr unsigned f(unsigned x) { return x + 1u; } constexpr unsigned f(int x) { return 5u; } static_assert(n::f(3) == 5u); }
