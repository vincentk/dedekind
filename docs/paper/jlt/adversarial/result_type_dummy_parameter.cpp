// expect: accept
// The pair of result_type_functions.cpp with a type parameter that nothing uses.
// They are now two templates, whose instances are distinct functions [temp.over.link]/2,
// and the standard accepts them. A function of the name declared beside them is preferred
// [over.match.best.general]/2.4, so the call below has a third type and value.
// Refused by: two definitions of a name that accept the same argument types give the same result type.
namespace n {
template <typename = void> constexpr int  f(unsigned x) { return 1; }
template <typename = void> constexpr long f(unsigned x) { return 2; }
constexpr long long f(unsigned x) { return 3; }
static_assert(n::f(1u) == 3);
}
