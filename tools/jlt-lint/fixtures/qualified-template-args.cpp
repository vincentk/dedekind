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

// The standard library's templates are not judged, nor an unevaluated
// operand.
inline auto boxed(int x) { return std::make_shared<const int>(x); }
template <typename T>
constexpr bool declared = std::is_same_v<decltype(same<const T&>(std::declval<T>())), const T&>;

}  // namespace jlt_listing

inline int harness(jlt_listing::G g) { return jlt_listing::same<const jlt_listing::G&>(g).v; }
