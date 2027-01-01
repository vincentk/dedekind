// expect: refused
// finding: exactly the type asked for
namespace n { constexpr unsigned f(unsigned x) { return x ? 1u : 0u; } }
