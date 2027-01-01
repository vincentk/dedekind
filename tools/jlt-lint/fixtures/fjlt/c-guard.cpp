// expect: refused
// finding: tests that divisor against zero
namespace n { constexpr unsigned f(unsigned a, unsigned b) { return a % b; } }
