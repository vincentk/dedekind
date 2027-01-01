// expect: accept
// Two functions of one name at int and at unsigned with the same body, the
// complement.  At 0, which both types represent, the results are -1 and
// 4294967295: different integers with the same bits, and each converts to
// the other.  These are the two instances of the template of
// conversion_template.cpp, written out as functions.
// Clause 2b: both apply at the use g(0), since 0 converts and fits.
// Under discussion: whether results are compared as integers or as bits.
namespace n {
constexpr unsigned g(unsigned x) { return ~x; }
constexpr int g(int x) { return ~x; }
static_assert(n::g(0) == ~0);  // -1
static_assert(n::g(0u) == 4294967295u);
static_assert(static_cast<unsigned>(n::g(0)) == n::g(0u));
static_assert(n::g(0) == static_cast<int>(n::g(0u)));
}
