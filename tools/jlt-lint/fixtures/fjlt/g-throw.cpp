// expect: refused
// finding: an exception thrown
namespace n { constexpr unsigned f(unsigned x) { return x == 0u ? throw 1 : x; } }
