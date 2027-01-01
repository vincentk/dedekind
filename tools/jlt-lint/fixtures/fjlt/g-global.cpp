// expect: refused
// finding: a variable at namespace scope
namespace n { unsigned g = 0u; constexpr unsigned f(unsigned x) { return x; } }
