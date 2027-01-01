// expect: refused
// finding: at the special values x = 4294967294: the definition at 3:34 gives 4294967292, and the one at 3:94 at the converted arguments gives 8589934588, not 4294967292
namespace n { constexpr unsigned twice(unsigned x) { return x + x; } constexpr unsigned long twice(unsigned long x) { return x + x; } }
