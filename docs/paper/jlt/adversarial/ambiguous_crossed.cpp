// expect: reject
// Two templates whose parameter types cross: neither is more specialised.
// Refused by the same condition.
namespace n {
template <typename T> struct O { T v; };
template <typename T, typename U> constexpr unsigned p(T, O<U>) { return 1u; }
template <typename T, typename U> constexpr unsigned p(O<T>, U) { return 2u; }
static_assert(n::p(O<unsigned>{1u}, O<unsigned>{1u}) == 1u);
}
