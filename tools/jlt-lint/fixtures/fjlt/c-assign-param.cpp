// expect: refused
// finding: compiler reports an error (within the grammar, C++ already refuses an assignment to a const parameter)
namespace n { constexpr unsigned f(const unsigned x, unsigned long n) { for (unsigned long i = 0; i < n; ++i) x = x; return x; } }
