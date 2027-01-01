// expect: accept
// Two templates, both viable at const int*.  The constrained one applies only
// where the other does, and the standard selects the other: parameter types
// are compared before constraints [over.match.best.general]/2.5,
// [temp.func.order]/6.2.2, /6.4.  The results differ here only to show which
// one is selected, so this pair is not coherent.
#include <type_traits>
namespace n {
template <typename T> concept PointerToConst = std::is_const_v<std::remove_pointer_t<T>>;
template <typename T> constexpr int f(T*) { return 1; }
template <PointerToConst T> constexpr int f(T) { return 2; }
constexpr int x = 0;
static_assert(PointerToConst<const int*>);
static_assert(n::f(&x) == 1);
}
