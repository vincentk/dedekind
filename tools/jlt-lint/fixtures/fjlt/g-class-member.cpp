// expect: refused
// finding: a member function
namespace n { struct S { unsigned a; constexpr unsigned get() const { return a; } }; }
