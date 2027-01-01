// expect: refused
// finding: a loop on a condition
namespace n { constexpr unsigned f(unsigned x) { unsigned y = x; while (y != 0u) { y = y - 1u; } return y; } }
