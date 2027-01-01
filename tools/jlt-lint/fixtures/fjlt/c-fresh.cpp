// expect: refused
// finding: a local has a name that is not in scope
namespace n { constexpr unsigned f(unsigned x) { unsigned y = x; unsigned z = y; return z; } constexpr unsigned g(unsigned x) { unsigned x2 = x; return x2; } struct S { unsigned a; constexpr unsigned operator()(unsigned b) const { unsigned a = b; return a; } }; }
