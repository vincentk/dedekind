// expect: refused
// finding: a definition calls only definitions before it
namespace n { constexpr unsigned f(unsigned x) { return x == 0u ? 0u : n::f(x - 1u); } }
