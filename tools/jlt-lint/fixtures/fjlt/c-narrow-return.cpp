// expect: refused
// finding: an implicit conversion from unsigned long to unsigned int narrows
namespace n { constexpr unsigned f(unsigned long x) { return x; } }
