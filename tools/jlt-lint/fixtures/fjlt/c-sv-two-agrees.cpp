// expect: admitted
// finding: agrees at the special values tested, x in {-2147483648, -2147483647, 0, 1, 2147483646, 2147483647}, y in {-2147483648, -2147483647, 0, 1, 2147483646, 2147483647}
namespace n { constexpr bool f(int x, int y) { return x < y; } constexpr bool f(long x, long y) { return x < y; } }
