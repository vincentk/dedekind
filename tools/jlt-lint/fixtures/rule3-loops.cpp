// Negative control for rules/rule3-no-loops.query: the gate must flag the
// loops whose end is not stated before they start, and no counted loop (Table
// 7: a counted for, a range-for over a sized range, the bound known before the
// first step, the counter and the bound not assigned in the body, no break,
// return or goto inside; Meyer and Ritchie's LOOP, whose count is fixed on
// entry).  Every finding is marked; the loops marked "sound" must not be
// flagged, and nothing outside the jlt_listing namespaces.  Standalone, no
// imports, so it is checked without the build.
#include <array>
#include <cstddef>

namespace jlt_listing {

// ---- sound: a counted for
constexpr std::size_t sum_for(std::size_t n) {
  std::size_t s = 0;
  for (std::size_t i = 0; i < n; ++i) s += i;  // sound
  return s;
}
constexpr std::size_t sum_literal() {
  std::size_t s = 0;
  for (std::size_t i = 0; i < 4; i++) s += i;  // sound
  return s;
}
constexpr std::size_t sum_const() {
  constexpr std::size_t n = 4;
  std::size_t s = 0;
  for (std::size_t i = 0; i < n; ++i) s += i;  // sound
  return s;
}
constexpr double trace(std::array<double, 9> a) {
  double t = 0;
  for (std::size_t i = 0; i < 3; ++i)  // sound
    for (std::size_t j = 0; j < 3; ++j)  // sound
      if (i == j) t += a[3 * i + j];
  return t;
}
constexpr std::size_t sum_array_size(std::array<std::size_t, 3> a) {
  std::size_t s = 0;
  for (std::size_t i = 0; i < a.size(); ++i) s += a[i];  // sound
  return s;
}

// ---- sound: a range-for over a sized range (an array)
constexpr std::size_t sum_range(const int (&xs)[3]) {
  std::size_t s = 0;
  for (int x : xs) s += static_cast<std::size_t>(x);  // sound
  return s;
}
constexpr std::size_t sum_std_array(std::array<std::size_t, 3> a) {
  std::size_t s = 0;
  for (std::size_t x : a) s += x;  // sound
  return s;
}

// ---- unsound: no count before the first step
namespace intro {
constexpr std::size_t halve(std::size_t n) {
  while (n > 1) n /= 2;  // finding 1
  return n;
}
constexpr std::size_t once(std::size_t n) {
  do --n;  // finding 2
  while (n > 0);
  return n;
}
}  // namespace intro

constexpr std::size_t counter_assigned(std::size_t n) {
  std::size_t s = 0;
  for (std::size_t i = 0; i < n; ++i) {  // finding 3
    s += i;
    i = i + 1;
  }
  return s;
}
constexpr std::size_t bound_assigned(std::size_t n) {
  std::size_t s = 0;
  for (std::size_t i = 0; i < n; ++i) {  // finding 4
    s += i;
    --n;
  }
  return s;
}
constexpr std::size_t breaks(std::size_t n) {
  std::size_t s = 0;
  for (std::size_t i = 0; i < n; ++i) {  // finding 5
    if (s > 10) break;
    s += i;
  }
  return s;
}
constexpr std::size_t returns(std::size_t n) {
  for (std::size_t i = 0; i < n; ++i)  // finding 6
    if (i * i > n) return i;
  return n;
}
constexpr std::size_t other_condition(std::size_t n) {
  std::size_t s = 0;
  for (std::size_t i = 0; s < n; ++i) s += i;  // finding 7
  return s;
}
constexpr std::size_t no_condition(std::size_t n) {
  std::size_t s = 0;
  for (std::size_t i = 0;; ++i) {  // finding 8
    if (i > n) return s;
    s += i;
  }
}

// Holes Copilot found on #1214, each a finding.
constexpr std::size_t aliased(std::size_t n) {
  std::size_t s = 0;
  for (std::size_t i = 0; i < n; ++i) {  // finding 10
    std::size_t& alias = i;  // a second name for the counter
    alias = 0;
    s += 1;
  }
  return s;
}
constexpr std::size_t narrow() {
  std::size_t s = 0;
  for (unsigned char i = 0; i < 256; ++i) s += i;  // finding 11: i < 256 in int
  return s;
}
constexpr std::size_t back(std::size_t n) {
  for (std::size_t i = 0; i < n; ++i) --i;  // finding 12: the body is the write
  return n;
}
constexpr std::size_t once_only(std::size_t n) {
  for (std::size_t i = 0; i < n; ++i) break;  // finding 13: the body is the jump
  return n;
}
constexpr std::size_t captured(std::size_t n) {
  std::size_t s = 0;
  for (std::size_t i = 0; i < n; ++i) {  // finding 14
    auto reset = [&] { i = 0; };  // the counter, captured by reference
    reset();
    s += 1;
  }
  return s;
}
constexpr std::size_t wide_bound(int k) {
  std::size_t s = 0;
  for (std::size_t i = 0; i < 4; ++i) s += static_cast<std::size_t>(k);  // sound
  return s;
}

// A counted for with an early exit, i < N && c: the counted loop with the
// step x = c ? s : x (docs/paper/jlt/lean/Jlt/Exit.lean), where the body is
// one assignment x = s, N is a bound as above that the body does not write,
// and c does not name the counter and writes nothing.
struct Remainders {
  unsigned a;
  unsigned b;
};
constexpr unsigned exit_gcd(unsigned a, unsigned b) {
  Remainders p{a, b};
  for (std::size_t i = 0; i < b && p.b != 0u; ++i)  // sound
    p = Remainders{p.b, p.a % p.b};
  return p.a;
}
constexpr unsigned exit_halve(unsigned n) {
  unsigned x = n;
  for (std::size_t i = 0; i < 32 && x != 1u; ++i) {  // sound
    x = x / 2u;
  }
  return x;
}
constexpr unsigned exit_names_counter(unsigned n) {
  unsigned x = n;
  for (std::size_t i = 0; i < 8 && i != x; ++i) x = x + 1u;  // finding 16: c names i
  return x;
}
constexpr unsigned exit_bound_is_state(unsigned n) {
  for (std::size_t i = 0; i < n && n != 0u; ++i) n = n / 2u;  // finding 17: N names x
  return n;
}
constexpr unsigned exit_bound_names_counter(unsigned n) {
  unsigned x = n;
  for (std::size_t i = 0; i < i + 1 && x != 0u; ++i) x = x / 2u;  // finding 18: N names i
  return x;
}
constexpr unsigned exit_two_statements(unsigned n) {
  unsigned x = n, y = 0u;
  for (std::size_t i = 0; i < 8 && x != 0u; ++i) {  // finding 19: not one assignment
    x = x / 2u;
    y = y + 1u;
  }
  return y;
}
constexpr unsigned exit_breaks(unsigned n) {
  unsigned x = n;
  for (std::size_t i = 0; i < 8 && x != 0u; ++i) {  // finding 20
    if (x == 3u) break;
  }
  return x;
}
constexpr unsigned exit_writes(unsigned n) {
  unsigned x = n, y = 0u;
  for (std::size_t i = 0; i < 8 && (y = x) != 0u; ++i) x = x / 2u;  // finding 21: c writes y
  return x + y;
}

// In a template, judged as written, once, whatever its instantiations.
template <typename T>
constexpr T counted_in_template(T x) {
  for (std::size_t i = 0; i < 4; ++i) x = x + x;  // sound
  return x;
}
template <typename T>
constexpr T halved_in_template(T x) {
  while (x > 1) x = x / 2;  // finding 15, once, though instantiated twice
  return x;
}
static_assert(counted_in_template(1) == 16 && counted_in_template(1uz) == 16uz);
static_assert(halved_in_template(9) == 1 && halved_in_template(9uz) == 1uz);

// A range with no size: its end is not known before the first step.
struct Unsized {
  struct It {
    std::size_t k;
    constexpr std::size_t operator*() const { return k; }
    constexpr It& operator++() {
      ++k;
      return *this;
    }
    constexpr bool operator!=(const It& o) const { return k != o.k; }
  };
  constexpr It begin() const { return {0}; }
  constexpr It end() const { return {3}; }
};
constexpr std::size_t sum_unsized(Unsized u) {
  std::size_t s = 0;
  for (std::size_t x : u) s += x;  // finding 9
  return s;
}

}  // namespace jlt_listing

// Outside the listings' namespaces: the harness, not judged.
inline std::size_t harness(std::size_t n) {
  std::size_t s = 0;
  while (s < n) ++s;
  return s;
}
