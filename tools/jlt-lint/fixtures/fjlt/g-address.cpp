// expect: refused
// finding: depends on where an object is stored
namespace n { constexpr bool f(const unsigned& x, const unsigned& y) { return &x == &y; } }
