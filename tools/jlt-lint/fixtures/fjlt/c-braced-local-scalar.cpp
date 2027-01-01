// expect: refused
// finding: a local not initialised by
// tau x{e}; is read only at an aggregate of the program, not at an atom.
namespace n { constexpr unsigned f(unsigned a) { unsigned x{a}; return x; } }
