// expect: admitted
// tau x{e}; is read as tau x = tau{e};, with the conditions of the aggregate:
// an element converted from unsigned to unsigned long widens (a narrowing
// conversion in braces is no program of C++).
namespace n { struct W { unsigned long v; }; constexpr unsigned long f(unsigned y) { W w{y}; return w.v; } static_assert(n::f(3u) == 3u); }
