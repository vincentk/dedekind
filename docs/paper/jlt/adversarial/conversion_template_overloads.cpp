// expect: accept
// A template and two functions of its name, each function with the body of
// the template's instance at its type: conversion_template.cpp and
// conversion_bits.cpp together.  At every exact call a function and the
// instance of the template at its type give the same result, as clause 2b
// asks of a template and an overload (Definition Coherence).
// At the use g(0) the function at unsigned applies as well, since 0 converts
// and fits, and gives 4294967295 where the other two give ~0: different
// integers with the same bits.
// Under discussion: whether results are compared as integers or as bits.
#include <concepts>
namespace n {
template <typename T> concept C = requires(T a) { { ~a } -> std::same_as<T>; };
template <typename T> requires C<T> constexpr T g(T x) { return ~x; }
constexpr unsigned g(unsigned x) { return ~x; }
constexpr int g(int x) { return ~x; }
static_assert(n::g(0) == ~0);
static_assert(n::g(0u) == 4294967295u);
static_assert(n::g<int>(0) == n::g(0));
static_assert(n::g<unsigned>(0u) == n::g(0u));
static_assert(static_cast<unsigned>(n::g(0)) == n::g(0u));
}
