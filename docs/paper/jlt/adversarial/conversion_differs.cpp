// expect: accept
// Two functions of one name at int and at unsigned, with different results.
// The literal 0 has type int, so the standard selects f(int) by exact match;
// f(unsigned) is viable at f(0) too, since 0 converts and fits.
// Clause 2b: both apply at the use f(0), and they give 2 and 1.
// Under discussion: coherence of overloads where an argument converts.
namespace n {
constexpr int f(unsigned x) { return 1; }
constexpr int f(int x) { return 2; }
static_assert(n::f(0) == 2);
static_assert(n::f(0u) == 1);
}
