// expect: refused
// finding: named without its arguments
namespace n { template <typename T> struct O { T v; }; constexpr unsigned f(unsigned x) { O o = O{x}; return o.v; } }
