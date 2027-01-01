// expect: admitted
// The reading of the forms of r-loop-exit.cpp and r-loop-two-locals.cpp: the
// counted loop over one struct whose step is a choice.  The step changes
// nothing once p.b is zero, and the choice guards the remainder.  The bound
// is b, which widens to size_t.
#include <cstddef>
namespace reading {
struct State { unsigned a; unsigned b; };
constexpr State steps(State p, std::size_t n) {
  for (std::size_t i = 0; i < n; ++i)
    p = p.b == 0u ? p : State{p.b, p.a % p.b};
  return p; }
constexpr unsigned gcd_read(unsigned a, unsigned b) {
  return reading::steps(State{a, b}, b).a; }
static_assert(reading::gcd_read(12u, 18u) == 6u);
}
