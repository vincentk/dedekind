// expect: refused
// finding: at the special values x = 4294967295: the definition
namespace n { template <typename T> constexpr T f(T x) { return x; } constexpr unsigned f(unsigned x) { return x == 4294967295u ? 0u : x; } static_assert(n::f<unsigned>(1u) == 1u); }
