// expect: refused
// finding: n is a variable of type size_t other than x
namespace n { constexpr unsigned long f(unsigned long n) { for (unsigned long i = 0; i < n; ++i) n = n + 1u; return n; } }
