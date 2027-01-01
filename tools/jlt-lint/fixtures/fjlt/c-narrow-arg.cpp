// expect: refused
// finding: an implicit conversion from int to unsigned int narrows: write static_cast<unsigned int>
namespace n { constexpr unsigned f(unsigned x) { return x; } constexpr unsigned g(int x) { return f(x); } }
