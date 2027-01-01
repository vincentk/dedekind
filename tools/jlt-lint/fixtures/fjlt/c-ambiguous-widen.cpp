// expect: refused
// finding: the compiler reports an error
namespace n { constexpr unsigned long f(int x) { return 0ul; } constexpr unsigned long f(unsigned long x) { return x; } constexpr unsigned long g(unsigned k) { return f(k); } }
