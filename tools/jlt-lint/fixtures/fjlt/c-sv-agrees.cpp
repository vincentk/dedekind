// expect: admitted
// finding: no call at a literal that the second represents; agrees at the special values tested, x in {0, 1, 2147483646, 2147483647}
namespace n { constexpr unsigned long f(int x) { return static_cast<unsigned long>(x); } constexpr unsigned long f(unsigned long x) { return x; } }
