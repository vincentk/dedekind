// expect: accept
// Two functions of one name at unsigned and at unsigned long, each x + x.
// At a value of type unsigned the standard selects the first by exact match;
// the second applies too, since the conversion does not narrow.
// Clause 2b: they differ where the sum wraps at 32 bits,
// 4294967294 against 8589934590, and the conversion of the result,
// unsigned to unsigned long, does not undo it.
// Refused by: coherence along the conversion of a value.
namespace n {
constexpr unsigned twice(unsigned x) { return x + x; }
constexpr unsigned long twice(unsigned long x) { return x + x; }
constexpr unsigned long g(unsigned x) { return twice(x); }
static_assert(n::g(3u) == 6ul);
static_assert(n::g(4294967295u) == 4294967294ul);
}
