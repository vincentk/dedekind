// expect: admitted
// A counted loop that stops early, beside its reading (conditions (a) to (f)
// of the paper's appendix on readings): the counted loop whose step is a
// choice.  Once the condition is false the step changes nothing, so the two
// agree at every argument.  Admitted by the reading of the exit (Jlt/Exit.lean,
// SExit).
#include <cstddef>
namespace reading {
struct State { unsigned a; unsigned b; };
constexpr State steps_exit(State p, std::size_t n) {
  for (std::size_t i = 0; i < n && p.b != 0u; ++i)
    p = State{p.b, p.a % p.b};
  return p; }
constexpr unsigned gcd_exit(unsigned a, unsigned b) {
  return reading::steps_exit(State{a, b}, b).a; }
constexpr State steps(State p, std::size_t n) {
  for (std::size_t i = 0; i < n; ++i)
    p = p.b == 0u ? p : State{p.b, p.a % p.b};
  return p; }
constexpr unsigned gcd_read(unsigned a, unsigned b) {
  return reading::steps(State{a, b}, b).a; }
constexpr bool agree(unsigned a, unsigned b) {
  return reading::gcd_exit(a, b) == reading::gcd_read(a, b); }
static_assert(reading::gcd_exit(12u, 18u) == 6u);
static_assert(reading::agree(12u, 18u));
static_assert(reading::agree(18u, 12u));
static_assert(reading::agree(0u, 0u));
static_assert(reading::agree(5u, 0u));
static_assert(reading::agree(0u, 5u));
static_assert(reading::agree(610u, 987u));
static_assert(reading::agree(4294967295u, 1024u));
static_assert(reading::gcd_exit(4294967295u, 4294967294u) == 1u);
}
