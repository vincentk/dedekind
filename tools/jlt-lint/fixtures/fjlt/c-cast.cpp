// expect: refused
// finding: casts at floating types
namespace n { constexpr unsigned f(double x) { return static_cast<unsigned>(x); } }
