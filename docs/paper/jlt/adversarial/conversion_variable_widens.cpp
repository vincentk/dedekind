// expect: accept
// A value of type unsigned is passed where the parameter is unsigned long.
// The conversion does not narrow: every value of unsigned is a value of
// unsigned long.  One definition of the name, so nothing is selected.
// The conversion of a value, where the other programs convert a literal.
namespace n {
constexpr unsigned long twice(unsigned long x) { return x + x; }
constexpr unsigned long g(unsigned x) { return twice(x); }
static_assert(n::g(3u) == 6ul);
static_assert(n::g(4294967295u) == 8589934590ul);
}
