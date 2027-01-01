// expect: refused
// finding: which is no local of the body
// The loop assigns a parameter and the result after it is no variable: the
// reading declares the variable of the loop, which a parameter already names.
namespace n { constexpr unsigned long f(unsigned long x, unsigned long n) { for (unsigned long i = 0; i < n; ++i) x = x + 1u; return x + 1u; } }
