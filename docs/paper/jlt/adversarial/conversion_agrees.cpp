// expect: accept
// Two functions of one name at int and at unsigned that agree at every value
// both types represent: below zero only the first is defined, and it gives 0.
// Clause 2b: both apply at the use clamp(7), and both give 7.
// Under discussion: coherence of overloads where an argument converts.
namespace n {
constexpr unsigned clamp(unsigned x) { return x; }
constexpr int clamp(int x) { return x < 0 ? 0 : x; }
static_assert(n::clamp(7) == 7);
static_assert(n::clamp(7u) == 7u);
static_assert(n::clamp(0) == 0);
static_assert(n::clamp(0u) == 0u);
}
