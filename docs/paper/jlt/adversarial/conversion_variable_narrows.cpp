// expect: accept
// A value of type int is passed where the parameter is unsigned.
// The standard converts it modulo 2^32; the conversion narrows, since
// unsigned does not represent the values of int below zero.
// Refused by: the conversion of a value that narrows.
namespace n {
constexpr unsigned id(unsigned x) { return x; }
constexpr unsigned g(int x) { return id(x); }
static_assert(n::g(7) == 7u);
static_assert(n::g(~0) == 4294967295u);
}
