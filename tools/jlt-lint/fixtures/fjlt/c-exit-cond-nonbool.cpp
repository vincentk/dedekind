// expect: refused
// finding: an implicit conversion from unsigned long to
// The exit condition is not of type bool: its contextual conversion is refused.
namespace n { constexpr unsigned long f(unsigned long x, unsigned long n) { for (unsigned long i = 0; i < n && x; ++i) x = x - 1u; return x; } }
