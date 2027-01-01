// expect: refused
// finding: not the variable of the return
namespace n { constexpr unsigned f(unsigned x, unsigned y, unsigned long n) { for (unsigned long i = 0; i < n; ++i) y = x; return x; } }
