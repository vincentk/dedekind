// expect: refused
// finding: a parameter by pointer
namespace n { constexpr unsigned f(const unsigned* x) { return 1u; } }
