// expect: refused
// finding: ImplicitValueInitExpr as an expression
// tau x{e}; is read as tau x = tau{e};, refused where tau{e} is: a field
// without its element.
namespace n { struct P { unsigned a; unsigned b; }; constexpr unsigned f(unsigned a) { P p{a}; return p.a; } }
