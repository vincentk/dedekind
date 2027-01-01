// expect: refused
// finding: CXXForRangeStmt
namespace n { struct A { unsigned v[2]; }; constexpr unsigned f(A a) { unsigned s = 0u; for (unsigned y : a.v) s = y; return s; } }
