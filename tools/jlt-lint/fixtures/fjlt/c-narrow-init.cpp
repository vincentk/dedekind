// expect: refused
// finding: an implicit conversion from unsigned int to int narrows
namespace n { constexpr int f(unsigned x) { int m = x; return m; } }
