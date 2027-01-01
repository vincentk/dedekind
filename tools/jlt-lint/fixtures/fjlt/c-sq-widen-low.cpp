// expect: admitted
// finding: agrees at the special values tested, x in {0, 1, 4294967294, 4294967295}
namespace n { constexpr unsigned low(unsigned x) { return x & 255u; } constexpr unsigned long low(unsigned long x) { return x & 255ul; } }
