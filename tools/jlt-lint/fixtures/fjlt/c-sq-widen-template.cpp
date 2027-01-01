// expect: refused
// finding: at the special values x = 0: the definition at 3:49 gives 0, and the one at 3:94 at the converted arguments gives 1, not 0
namespace n { template <typename T> constexpr T f(T x) { return x; } constexpr unsigned long f(unsigned long x) { return x + 1ul; } constexpr unsigned g(unsigned k) { return f(k); } }
