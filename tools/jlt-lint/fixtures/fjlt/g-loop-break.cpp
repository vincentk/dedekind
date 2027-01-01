// expect: refused
// finding: BreakStmt in the body of a loop
#include <cstddef>
namespace n { struct P { unsigned a; unsigned b; }; constexpr unsigned f(unsigned a, unsigned b) { P p = P{a, b}; for (std::size_t i = 0; i < b; ++i) { if (p.b == 0u) break; p = P{p.b, p.a % p.b}; } return p.a; } }
