// expect: refused
// finding: a shift by a constant
namespace n { constexpr unsigned f(unsigned x) { return x << 1u; } }
