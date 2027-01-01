// expect: refused
// finding: a declaration without a definition (the grammar has no prototype, so a call before its definition does not compile without one)
namespace n { constexpr unsigned g(unsigned x); constexpr unsigned f(unsigned x) { return n::g(x); } constexpr unsigned g(unsigned x) { return x; } }
