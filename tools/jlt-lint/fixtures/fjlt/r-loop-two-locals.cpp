// expect: refused
// finding: a block over several variables is sugar of Jlt that the mode does not read
// A loop over two locals, beside its reading (conditions (a) to (f) of the
// paper's appendix on readings): the loop over one struct of them, whose one
// assignment is the sequence of the body's assignments composed.  The struct
// is the reading's, and its name is fresh.  steps_exit is admitted by the
// reading of the exit (Jlt/Exit.lean, SExit); gcd_locals is refused, at its
// block only, until the mode reads the form over two locals.
#include <cstddef>
namespace reading {
constexpr unsigned gcd_locals(unsigned a, unsigned b) {
  std::size_t n = b;
  for (std::size_t i = 0; i < n && b != 0u; ++i) {
    unsigned r = a % b;
    a = b;
    b = r; }
  return a; }
struct State { unsigned a; unsigned b; };
constexpr State steps_exit(State p, std::size_t n) {
  for (std::size_t i = 0; i < n && p.b != 0u; ++i)
    p = State{p.b, p.a % p.b};
  return p; }
constexpr unsigned gcd_exit(unsigned a, unsigned b) {
  return reading::steps_exit(State{a, b}, b).a; }
constexpr bool agree(unsigned a, unsigned b) {
  return reading::gcd_locals(a, b) == reading::gcd_exit(a, b); }
static_assert(reading::gcd_locals(12u, 18u) == 6u);
static_assert(reading::agree(12u, 18u));
static_assert(reading::agree(18u, 12u));
static_assert(reading::agree(0u, 0u));
static_assert(reading::agree(5u, 0u));
static_assert(reading::agree(0u, 5u));
static_assert(reading::agree(610u, 987u));
static_assert(reading::agree(4294967295u, 4294967294u));
}
