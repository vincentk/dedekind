// expect: admitted
// tau x{e}; at an aggregate of the program, read as tau x = tau{e};
// ([dcl.init.list]/3.4).
namespace n { struct Pair { unsigned a; unsigned b; }; constexpr unsigned f(unsigned a, unsigned b) { Pair p{a, b}; return p.b; } static_assert(n::f(1u, 2u) == 2u); }
