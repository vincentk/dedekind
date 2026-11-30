// Negative control for rules/rule1-qualified-template-args.query: an explicit
// template argument of a function template of the program that is a
// reference or cv-qualified names an instantiation deduction never gives.
// Each planted case inside jlt_listing is labelled; the harness outside
// repeats them and must not count.  Standalone, no imports.
#include <memory>
#include <type_traits>
#include <utility>

namespace jlt_listing {

template <typename T>
constexpr T same(T x) {
  return x;
}

struct G {
  int v = 0;
};

constexpr int by_reference(G g) {
  return same<G&>(g).v;  // qualified-template-args 1
}

constexpr int by_const(G g) {
  return same<const G>(g).v;  // qualified-template-args 2
}

using CG = const G;
constexpr int through_alias(G g) {
  return same<CG>(g).v;  // qualified-template-args 3
}

template <typename T>
constexpr int in_a_template(T x) {
  return same<const T&>(x) == x;  // qualified-template-args 4
}

constexpr int plain(G g) { return same<G>(g).v; }

// Outside a function body: a variable's initialiser, a static_assert, a
// default argument, a default member initialiser; and a dependent member.
inline constexpr int initialised = same<const G>(G{}).v;  // qualified-template-args 5
static_assert(same<const int>(1) == 1);  // qualified-template-args 6
constexpr int with_default(G g, int n = same<const G>(G{}).v) {  // qualified-template-args 7
  return g.v + n;
}
struct Holder {
  G g{};
  int n = same<const G>(g).v;  // qualified-template-args 8
};
// The address of a dependent name may be a variable template's: not read.
struct VT {
  template <class U>
  static constexpr int v = 1;
};
template <class T>
constexpr const int* address_of = &T::template v<const int>;
// A function template's, resolved in an instantiation: read.
struct MT {
  template <class U>
  static constexpr int make(U) { return 1; }
};
template <class T>
constexpr int (*function_address)(const int) = &T::template make<const int>;  // qualified-template-args 10
inline constexpr int made = function_address<MT>(1);
// A plain argument substituted with a qualified type elsewhere is the
// instantiator's: not counted here.
template <class T>
constexpr int forwards(T x) {
  return same<T>(x).v;
}
inline constexpr int forwarded = forwards<const G>(G{});  // qualified-template-args 11
// A member alias of an instance: the const is the instantiator's.
template <class T>
struct Aliased {
  using type = T;
  static constexpr int f(T t) { return same<type>(t).v; }
};
inline constexpr int aliased = Aliased<const G>::f(G{});
// Declared before it is defined: its instance is met first, the template's
// own qualified argument is still reported.
template <typename T>
constexpr int declared_first(T x);
template <typename T>
constexpr int declared_first(T x) {
  return same<const T>(x).v;  // qualified-template-args 12
}
inline constexpr int used = declared_first(G{});
// Two calls in one macro expansion are two places.
#define BOTH(g) (same<G>(g).v + same<const G>(g).v)
constexpr int both(G g) { return BOTH(g); }  // qualified-template-args 13
// A variable template named through a dependent scope is no call: not read.
template <typename T>
concept holds_const = T::template holds<const int>;
template <typename T>
constexpr int member_call(const T& t) {
  return t.template get<const int>();  // qualified-template-args 9
}

// The standard library's templates are not judged, nor an unevaluated
// operand.
inline auto boxed(int x) { return std::make_shared<const int>(x); }
template <typename T>
constexpr bool declared = std::is_same_v<decltype(same<const T&>(std::declval<T>())), const T&>;

}  // namespace jlt_listing

inline int harness(jlt_listing::G g) { return jlt_listing::same<const jlt_listing::G&>(g).v; }
