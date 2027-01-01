// expect: refused
// finding: depends on an address
namespace n { constexpr bool f(const unsigned& x, const unsigned& y) { return &x == &y; } }
