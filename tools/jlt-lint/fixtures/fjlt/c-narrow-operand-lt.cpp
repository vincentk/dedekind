// expect: refused
// finding: an implicit conversion from int to unsigned int narrows
namespace n { constexpr bool f(int i, unsigned k) { return i < k; } }
