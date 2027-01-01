// expect: refused
// finding: a reference not to const
namespace n { constexpr unsigned f(unsigned& x) { return x; } }
