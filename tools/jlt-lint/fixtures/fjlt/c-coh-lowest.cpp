// expect: refused
// finding: at the special values x = -2147483648: the definition
namespace n { template <typename T> constexpr T f(T x) { return x; } constexpr int f(int x) { return x < 0 ? 0 : x; } static_assert(n::f<int>(1) == 1); }
