// expect: refused
// finding: at the special values x = -2147483648: the definition
namespace n { constexpr long f(int x) { return x < 0 ? 0l : static_cast<long>(x); } constexpr long f(long x) { return x; } }
