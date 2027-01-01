// expect: refused
// finding: whose condition is not
// The exit is read only as i < N && c: (i < N && c) && d is not read.
namespace n { constexpr unsigned long f(unsigned long x, unsigned long n) { for (unsigned long i = 0; i < n && x != 0u && x != 5u; ++i) x = x - 1u; return x; } }
