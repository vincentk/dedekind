// expect: refused
// finding: at the converted arguments gives 1, not 0
namespace n { template <typename T> constexpr T f(T x) { return x; } constexpr unsigned f(unsigned x) { return x + 1u; } static_assert(n::f(0) == 0); }
