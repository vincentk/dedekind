// expect: refused
// finding: the variable of the loop
// The exit whose bound names the variable of the loop: the standard reads the
// bound at each test, the reading of the exit once.
namespace n { struct P { unsigned a; unsigned b; }; constexpr unsigned f(unsigned a, unsigned b) { P p = P{a, b}; for (unsigned long i = 0; i < p.b && p.b != 0u; ++i) p = P{p.b, p.a % p.b}; return p.a; } }
