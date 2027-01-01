// expect: accept
// Two functions of one name at unsigned and at unsigned long, each x & 255.
// At a value of type unsigned the standard selects the first by exact match;
// the second applies too, since the conversion does not narrow.
// Clause 2b: they agree at every value of unsigned, up to the conversion of
// the result: & commutes with widening.
namespace n {
constexpr unsigned low(unsigned x) { return x & 255u; }
constexpr unsigned long low(unsigned long x) { return x & 255ul; }
constexpr unsigned long g(unsigned x) { return low(x); }
static_assert(n::g(511u) == 255ul);
static_assert(n::g(4294967295u) == 255ul);
}
