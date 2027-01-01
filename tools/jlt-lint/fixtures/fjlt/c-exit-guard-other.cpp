// expect: refused
// finding: the divisor of % is not guarded
// The exit condition tests p.a, the step divides by p.b.
namespace n { struct P { unsigned a; unsigned b; }; constexpr P f(P p, unsigned long n) { for (unsigned long i = 0; i < n && p.a != 0u; ++i) p = P{p.b, p.a % p.b}; return p; } }
