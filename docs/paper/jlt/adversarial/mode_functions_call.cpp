// expect: reject
// The pair of mode_functions.cpp at an ordinary call: ambiguous [over.match.best.general]/3.
namespace n {
constexpr unsigned f(unsigned x) { return x; }
constexpr unsigned f(const unsigned& x) { return x; }
static_assert(n::f(1u) == 1u);
}
