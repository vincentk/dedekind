// expect: refused
// finding: an implicit conversion from int to unsigned int narrows: write static_cast<unsigned int>
namespace n { constexpr bool f(int i, unsigned k) { return i == k; } }
