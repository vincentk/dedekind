// expect: admitted
// The exit with a bound that is a variable of type size_t.
#include <cstddef>
namespace n { struct P { unsigned a; unsigned b; }; constexpr P f(P p, std::size_t n) { for (std::size_t i = 0; i < n && p.b != 0u; ++i) p = P{p.b, p.a % p.b}; return p; } static_assert(n::f(P{12u, 18u}, 5uz).a == 6u); }
