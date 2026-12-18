// Negative control for rules/rule2-by-type.query and rules/admitted.query:
// a monoid named by its unit, and three templates against it: one whose body
// uses only the promised operation (admitted), one that uses + (not
// admitted: finding 1), and one under a disjunction no rule reads
// (undecided: finding 2).  Standalone.
#include <algorithm>
#include <array>
#include <bit>
#include <compare>
#include <concepts>
#include <functional>
#include <ranges>
#include <type_traits>
#include <utility>

namespace jlt_listing {

template <typename E>
constexpr bool assoc = false;
template <typename E>
struct op_of {};
template <typename E>
using carrier_t = decltype(E{}());
template <typename E>
using op_t = typename op_of<E>::type;
template <typename E>
concept Mon = requires {
  E{}();
  typename op_t<E>;
} && requires(carrier_t<E> a, carrier_t<E> b) {
  { op_t<E>{}(a, b) } -> std::same_as<carrier_t<E>>;
} && assoc<E>;

template <typename E>
  requires Mon<E>
constexpr carrier_t<E> twice(carrier_t<E> x) {
  return op_t<E>{}(x, x);  // admitted: the operation is promised
}
template <typename E>
  requires Mon<E>
constexpr carrier_t<E> doubled(carrier_t<E> x) {
  return x + x;  // finding 1: + is not promised
}
template <typename E>
  requires Mon<E> || (sizeof(E) == 1)
constexpr int either(E) {  // finding 2: undecided, a disjunction
  return 0;
}

// Known archetype escapes, each of which must come out refused or undecided
// (the practitioner's cold read of 2026-11-22).

// 1. A required call with no result type: the result is not invented.
template <typename F, typename E>
concept Applies = Mon<E> && requires(F f, carrier_t<E> x) { f(x); };
template <typename F, typename E>
  requires Applies<F, E>
constexpr carrier_t<E> applied(F f, carrier_t<E> x) {
  return f(x);  // finding 3: undecided, a required call without a result type
}

// 2. An input range has no size, though the archetype of a sized one would.
template <std::ranges::input_range R>
constexpr auto counted(R r) {
  return std::ranges::size(r);  // finding 4: not admitted, no size promised
}

// 3. An if constexpr: the archetypes take one branch only.
template <typename E>
  requires Mon<E>
constexpr carrier_t<E> branching(carrier_t<E> x) {
  if constexpr (std::integral<carrier_t<E>>)
    return x + 1;  // never checked at an archetype
  else
    return x;
}  // finding 5: undecided, an if constexpr

// 4. The use names an overload set: at the archetypes of the looser one, the
// tighter sibling is chosen, and the looser body would go unchecked.  The
// parameter is E itself, so that partial ordering compares the two and the
// tighter constraint wins (over carrier_t<E>, an alias of a decltype, the two
// would be ambiguous instead).
template <typename E>
  requires Mon<E>
constexpr E pick(E x) {
  return x + x;  // finding 6: undecided, the use resolves to the sibling
}
template <typename E>
  requires Mon<E> && std::copyable<E>
constexpr E pick(E x) {
  return x;  // admitted: chosen, and its body uses nothing unpromised
}

// 5. Constraints that come with a type in the signature.  A class whose
// constraints ask a law the templates below do not state.
template <typename E>
constexpr bool comm = false;
template <typename E>
  requires Mon<E> && comm<E>
struct Commuted {
  carrier_t<E> v;
};
// Admitted: whoever calls it holds a Commuted<E>, so comm<E> holds, and it
// is read as if stated (implied bounds, after Rust's RFC 2089).
template <typename E>
  requires Mon<E>
constexpr carrier_t<E> swapped(const Commuted<E>& c) {
  return op_t<E>{}(c.v, c.v);
}
// Finding 8: not admitted, the result type asks comm<E>, which nothing the
// caller holds guarantees: the constraints do not suffice to call it.
template <typename E>
  requires Mon<E>
constexpr Commuted<E> commuted(carrier_t<E> x) {
  return {x};
}

// 6. A result a shape asks only to be convertible to the carrier, read as if
// it were same_as but forced through a conversion: the archetype's result
// converts on the spot and is good for nothing else.
template <typename E>
concept LooseMon = requires {
  E{}();
  typename op_t<E>;
} && requires(carrier_t<E> a, carrier_t<E> b) {
  { op_t<E>{}(a, b) } -> std::convertible_to<carrier_t<E>>;
};
// Admitted: each result goes into a declared carrier or the return, the
// sugar's copy-initialisation of a T (Table 7).
template <typename E>
  requires LooseMon<E>
constexpr carrier_t<E> thrice(carrier_t<E> x) {
  const carrier_t<E> y = op_t<E>{}(x, x);
  return op_t<E>{}(y, x);
}
// Finding 10: not admitted, the inner result goes straight into a call,
// converted to whatever parameter type resolution picks there, which a real
// operation's overloads may pick differently.
template <typename E>
  requires LooseMon<E>
constexpr carrier_t<E> nested(carrier_t<E> x) {
  return op_t<E>{}(op_t<E>{}(x, x), x);
}
// Finding 9: not admitted, the result is kept under a name of its own type
// and converted later, which the shape does not promise.
template <typename E>
  requires LooseMon<E>
constexpr carrier_t<E> kept(carrier_t<E> x) {
  auto r = op_t<E>{}(x, x);
  return op_t<E>{}(r, x);
}

// 7. An integer parameter, checked at the smallest and the largest integer
// type its constraint admits (here bool and unsigned long long).
// Finding 11: not admitted, at bool the sum is an int, and braces do not
// narrow it back; at the largest type it compiles.
template <std::unsigned_integral N>
constexpr N summed(N a, N b) {
  return N{a + b};
}
// Admitted: the conversion written as a call, the kernel's (Cast:integer).
template <std::unsigned_integral N>
constexpr N cast_sum(N a, N b) {
  return static_cast<N>(a + b);
}

// 8. More of each rule, from the cold read of #1212.
// Finding 12: not admitted, the proxy converted in a constructor's argument,
// not into a declared carrier: late.
template <typename E>
struct Boxed {
  carrier_t<E> v;
};
template <typename E>
  requires LooseMon<E>
constexpr Boxed<E> boxed(carrier_t<E> x) {
  return Boxed<E>{op_t<E>{}(x, x)};
}
// Finding 13: not admitted, std::countr_zero refuses the character types,
// which lie between the smallest and the largest integer type admitted.
template <std::unsigned_integral N>
  requires(!std::same_as<N, bool>)
constexpr int zeros(N n) {
  return std::countr_zero(n);
}
// An overloaded pair whose result has a destructor, so that the call form's
// call sits under a temporary.  The looser one is undecided, resolved to
// its sibling; the tighter one is admitted.
struct Owned {
  int v;
  constexpr ~Owned() {}
};
template <typename E>
  requires Mon<E>
constexpr Owned listed(E x) {
  return Owned{x + x};
}
template <typename E>
  requires Mon<E> && std::copyable<E>
constexpr Owned listed(E) {
  return Owned{0};
}

// 9. From Copilot's round on #1212.
// Finding 14: not admitted, the proxy kept in a local and moved into the
// conversion later.
template <typename E>
  requires LooseMon<E>
constexpr carrier_t<E> moved(carrier_t<E> x) {
  auto r = op_t<E>{}(x, x);
  return static_cast<carrier_t<E>>(std::move(r));
}
// Undecided: two integer parameters, which the probe would check only on the
// diagonal (unsigned against unsigned long long is where std::min fails).
template <std::unsigned_integral A, std::unsigned_integral B>
constexpr A smaller(A a, B b) {
  return std::min(a, b);
}
// Admitted: T and U are one carrier through the member type they equal.
template <typename F>
concept HasDomain = requires { typename F::Domain; };
template <HasDomain F, std::semiregular T, std::semiregular U>
  requires std::same_as<typename F::Domain, T> &&
           std::same_as<typename F::Domain, U>
constexpr T same_through(F, U u) {
  return u;
}

// 10. A negation in a callee (the theoretician's counterexample on #1212):
// at an archetype every undeclared law is false, so !idem<E> holds there by
// default and fails at an idempotent monoid.
template <typename E>
constexpr bool idem = false;
template <typename E>
  requires Mon<E> && (!idem<E>)
constexpr carrier_t<E> twice_strict(carrier_t<E> x) {
  return op_t<E>{}(x, x);  // admitted: the negation is assumed, Mon grants op
}
template <typename E>
  requires Mon<E>
constexpr carrier_t<E> via_strict(carrier_t<E> x) {
  return twice_strict<E>(x);  // undecided: the callee's negation
}

// 11. One fixture per generator rule that had none (the code reader on
// #1212).
// A plain parameter, semiregular: a default value is promised.
template <std::semiregular T>
constexpr T fresh(T x) {
  T t{};
  t = x;
  return t;
}
// Finding 15: not admitted, copyable promises no default value.
template <std::copyable T>
constexpr T fresh_copyable(T) {
  return T{};
}
// Finding 16: not admitted, the proxy in a branch of ?: is not a declared T.
template <typename E>
  requires LooseMon<E>
constexpr carrier_t<E> branched(carrier_t<E> x) {
  return sizeof(int) > 1 ? op_t<E>{}(x, x) : x;
}
// Finding 17: not admitted, the proxy compared, not converted into a T.
template <typename E>
concept LooseEqMon = LooseMon<E> && std::equality_comparable<carrier_t<E>>;
template <typename E>
  requires LooseEqMon<E>
constexpr bool compared(carrier_t<E> x) {
  return op_t<E>{}(x, x) == x;
}
// An arrow by its member types, its result only convertible to its codomain:
// admitted where the result initialises a declared codomain.
template <typename F>
concept MemberArrow = requires(const F& f, const typename F::Domain& x) {
  typename F::Domain;
  typename F::Codomain;
  { f(x) } -> std::convertible_to<typename F::Codomain>;
};
template <MemberArrow F>
constexpr typename F::Codomain applied_once(const F& f, typename F::Domain x) {
  const typename F::Codomain y = f(x);
  return y;
}
// A constraint on the integer parameter alone is left to the compiler at
// each integer type: admitted.
template <std::unsigned_integral N>
  requires(sizeof(N) >= 4)
constexpr N wide(N n) {
  return static_cast<N>(n + n);
}
// A class whose constraint the reader cannot read (a disjunction): its
// implied reading is dropped, and the use shows that it holds.  Admitted.
template <typename E>
  requires Mon<E> || (sizeof(E) == 1)
struct Either {
  carrier_t<E> v;
};
template <typename E>
  requires Mon<E>
constexpr carrier_t<E> either_value(const Either<E>& e) {
  return e.v;
}

// 12. A floating-point parameter, checked at float, double and long double.
template <std::floating_point F>
constexpr F halved(F x) {
  return x / 2;
}
// Finding 18: not admitted, std::bit_cast<int> compiles at float, not at
// double: the types beyond the first one admitted are checked too.
template <std::floating_point F>
constexpr int as_int(F x) {
  return std::bit_cast<int>(x);
}

// 13. A callee's negation of a structural concept of the program: an
// archetype has only what Mon promises, so its carrier is not Nullary, but a
// model's carrier may be (a function object), and there the call fails
// (Copilot on #1213).  Undecided.
template <typename T>
concept Nullary = requires(const T& t) { t(); };
template <typename E>
  requires Mon<E> && (!Nullary<carrier_t<E>>)
constexpr carrier_t<E> twice_plain(carrier_t<E> x) {
  return op_t<E>{}(x, x);
}

// Undecided: the callee's negation holds at the archetype and not at every
// model.
template <typename E>
  requires Mon<E>
constexpr carrier_t<E> via_plain(carrier_t<E> x) {
  return twice_plain<E>(x);
}

// 14. A negation on a constrained call operator of a class template, a
// member that is no template of its own (Copilot on #1213).  Undecided.
template <typename E>
struct Strict {
  constexpr carrier_t<E> operator()(carrier_t<E> x) const
    requires(!idem<E>)
  {
    return op_t<E>{}(x, x);
  }
};
template <typename E>
  requires Mon<E>
constexpr carrier_t<E> via_member(carrier_t<E> x) {
  return Strict<E>{}(x);
}


// Two requirements no rule reads: the first decides, the survey names both.
template <typename E>
  requires(!std::same_as<E, bool>) && (Mon<E> || assoc<E>)
constexpr int twice_unread(E) {  // admitted: each clause, the negation assumed
  return 0;
}

// A parameter nothing constrains, named bare: System F's type variable, the
// carrier, which promises a copy and nothing else.  Met inside another
// type, it is not bare: there its archetype comes from that type's own
// constraints, read as implied ones (Commuted<T>: Mon<T> && comm<T>).
template <typename E, typename T>
  requires Mon<E>
constexpr T passed(carrier_t<E>, T t) {
  return t;  // admitted: a T is only passed on
}
template <typename E, typename T>
  requires Mon<E>
constexpr T added(carrier_t<E>, T t) {
  return t + t;  // not admitted: nothing promises + on T
}
template <typename E, typename T>
  requires Mon<E>
constexpr int inside(carrier_t<E>, const Commuted<T>&) {  // admitted: T from Commuted's constraints
  return 0;
}

// The reason's place around a disjunction, as a walk from the left meets
// it: the disjunction before an unread atom to its right, an unread atom to
// its left before the disjunction.
template <typename E>
  requires(Mon<E> || (sizeof(E) == 1)) && std::same_as<E, E>
constexpr int disjunction_first(E) {  // undecided: a disjunction, also same_as
  return 0;
}
template <typename E>
  requires std::same_as<E, E> && (Mon<E> || (sizeof(E) == 1))
constexpr int same_as_first(E) {  // undecided: same_as, also a disjunction
  return 0;
}

// A total order: its archetype has == and the four comparisons, giving
// bool, and nothing else: no three-way comparison, no default value.
template <typename T>
  requires std::totally_ordered<T>
constexpr bool between(T a, T b, T c) {
  return a <= b && b <= c;  // admitted: the comparisons are promised
}
template <typename T>
  requires std::totally_ordered<T>
constexpr auto three_way(T a, T b) {
  return a <=> b;  // not admitted: <=> is not promised
}
template <typename T>
  requires std::totally_ordered<T>
constexpr T zero_of(T) {
  return T{};  // not admitted: no default value
}
template <typename T>
  requires std::totally_ordered<T> && std::regular<T>
constexpr T smaller_or_default(T a, T b) {
  return a < b ? a : T{};  // admitted: an order and a default value
}

// A result type that asks only what the template states: Run<T> under the
// same Stepped<T> and copyable<T>.  It cannot ask more, so where the
// archetype fails it, the archetype misses a stated constraint (no rule
// builds step for it): undecided, not a refusal, unlike commuted above.
template <typename T>
  requires std::unsigned_integral<T>
constexpr T step(const T& t) {
  return t + 1;
}
template <typename T>
concept Stepped = requires(const T& n) {
  { step(n) } -> std::convertible_to<T>;
};
template <Stepped T>
  requires std::copyable<T>
struct Run {
  T at;
};
template <Stepped T>
  requires std::copyable<T>
constexpr Run<T> run_at(T x) {
  return {x};
}

// The same law asked of another argument: Commuted<E> asks comm<E>, the
// template states comm<F> only, so the result asks more (review of #1242:
// atoms compared without their arguments would have excused it).
template <typename E, typename F>
  requires Mon<E> && Mon<F> && comm<F>
constexpr Commuted<E> commuted_other(carrier_t<E> x, carrier_t<F>) {
  return {x};
}

// A conjunction where an operator&& of the program is visible, as dedekind's
// predicate algebra declares one: clang keeps Mon<E> && assoc<E>, its right
// operand type-dependent, as an overloaded call, which the constraint still
// normalizes as a conjunction ([temp.constr.normal]); the same for ||.
struct Pred {};
template <typename P, typename Q>
  requires std::same_as<P, Pred> && std::same_as<Q, Pred>
constexpr Pred operator&&(P, Q) {
  return {};
}
template <typename P, typename Q>
  requires std::same_as<P, Pred> && std::same_as<Q, Pred>
constexpr Pred operator||(P, Q) {
  return {};
}
template <typename E>
concept MonLaw = Mon<E> && assoc<E>;
template <typename E>
  requires MonLaw<E>
constexpr carrier_t<E> twice_overloaded(carrier_t<E> x) {
  return op_t<E>{}(x, x);  // admitted: read through the overloaded &&
}
template <typename E>
  requires MonLaw<E>
constexpr carrier_t<E> doubled_overloaded(carrier_t<E> x) {
  return x + x;  // not admitted: + is not promised, behind the overloaded && too
}
template <typename E>
  requires Mon<E> || assoc<E>
constexpr int either_overloaded(E) {  // admitted: each clause, the law a carrier
  return 0;
}
// A disjunction read clause by clause: each clause its own archetypes, the
// body checked at each.  Admitted where every clause admits it; not
// admitted where one does not, a caller meeting only that clause could
// break it.
template <typename E>
  requires Mon<E> || MonLaw<E>
constexpr carrier_t<E> twice_either(carrier_t<E> x) {
  return op_t<E>{}(x, x);  // admitted: the operation in both clauses
}
template <typename E>
  requires Mon<E> || MonLaw<E>
constexpr carrier_t<E> doubled_either(carrier_t<E> x) {
  return x + x;  // not admitted: + in neither clause
}

// An undecided clause before one not admitted: not admitted, since a caller
// meeting the second may break the body.
template <typename E>
  requires(sizeof(E) == 2) || Mon<E>
constexpr carrier_t<E> doubled_late(carrier_t<E> x) {
  return x + x;  // not admitted: clause 2 promises no +
}
// The disjunction inside a concept of the program, normalized through it.
template <typename E>
concept EitherMon = Mon<E> || MonLaw<E>;
template <typename E>
  requires EitherMon<E>
constexpr carrier_t<E> twice_through(carrier_t<E> x) {
  return op_t<E>{}(x, x);  // admitted: through EitherMon's two clauses
}
// A count beside the disjunction: the clauses read with the count atom.
template <std::unsigned_integral N, typename E>
  requires Mon<E> || MonLaw<E>
constexpr carrier_t<E> twice_counted(carrier_t<E> x, N) {
  return op_t<E>{}(x, x);  // admitted
}
// A result type refusing a clause's archetype: in a clause, the result's
// constraints are not compared with the template's, so undecided.
template <typename T>
  requires(Stepped<T> && std::copyable<T>) || Mon<T>
constexpr Run<T> run_either(T x) {  // undecided: in a clause, the result type
  return {x};
}

// In a clause, a parameter only another clause constrains is constrained by
// nothing: a caller meeting this clause may pass any type, so its archetype
// is the carrier.
template <typename E, typename T>
  requires Mon<E> || Mon<T>
constexpr int either_param(E, T) {
  return 0;  // admitted: in each clause the other parameter is a carrier
}
template <typename E, typename T>
  requires Mon<E> || Mon<T>
constexpr T added_either(T t) {
  return t + t;  // not admitted: clause 1 promises nothing of T
}

// Another operator is an atom, not a disjunction.
template <typename E>
  requires Mon<E> && (sizeof(E) > 1)
constexpr int sized(E) {  // undecided: an atom of another form
  return 0;
}

// A required call of a function of the program, by name, its result
// constrained by a concept other than same_as or convertible_to: the
// function is called at the archetypes, and the compiler checks the result.
template <std::regular T>
constexpr std::array<T, 2> pair_of(T x) {
  return {x, x};  // admitted
}
template <typename T>
concept Paired = std::regular<T> && requires(T x) {
  { pair_of(x) } -> std::ranges::input_range;
};
template <typename T>
  requires Paired<T>
constexpr bool paired_nonempty(T x) {
  const auto p = pair_of(x);
  return std::ranges::begin(p) != std::ranges::end(p);  // admitted
}
template <typename T>
  requires Paired<T>
constexpr T paired_sum(T x) {
  const auto p = pair_of(x);
  return *std::ranges::begin(p) + x;  // not admitted: + is not promised
}
// A result the archetypes' call misses: the use does not resolve.
template <typename T>
concept PairedCount = std::regular<T> && requires(T x) {
  { pair_of(x) } -> std::integral;
};
template <typename T>
  requires PairedCount<T>
constexpr int paired_count(T) {  // undecided: the appendix did not compile
  return 0;
}
// A result constraint that holds at real types (int) and fails at the
// archetype, which has no order: undecided, not not admitted.
template <typename T>
concept PairedOrdered = std::regular<T> && requires(T x) {
  { pair_of(x) } -> std::totally_ordered;
};
template <typename T>
  requires PairedOrdered<T>
constexpr int paired_ordered(T) {  // undecided: the appendix did not compile
  return 0;
}
// The real function is called at the archetypes: its result is checked as it
// is, not as the concept promises (the hypothesis of a call by name).
template <typename T>
  requires Paired<T>
constexpr bool paired_size(T x) {
  return pair_of(x).size() == 2;  // admitted
}

// A negation inside a requires-expression of a callee's concept: at the
// archetype the law is false by default, so the negation holds there and the
// callee resolves as it would not at a model of the law.
template <class T>
inline constexpr bool idem_h = false;
template <class T>
concept NotIdem = requires { requires !idem_h<T>; };
template <std::regular T>
  requires NotIdem<T>
constexpr int h(T) {
  return 0;
}
template <std::regular T>
  requires idem_h<T>
constexpr std::array<int, 1> h(T) {
  return {0};
}
template <std::regular T>
constexpr int use_h(T x) {
  return h(x) + 1;  // undecided: a callee asks a negated constraint
}

// An operator is not a call by name: at a real type the built-in candidates
// take part, at an archetype only the program's generic operator.
namespace ops {
template <class X>
struct wrapped {
  X v;
  constexpr int size() const { return 1; }
};
template <std::copyable X>
constexpr wrapped<X> operator+(X a, X) {
  return {a};
}
template <typename T>
concept Addable = std::copyable<T> && requires(T a, T b) {
  { a + b } -> std::copyable;
};
template <typename T>
  requires Addable<T>
constexpr int add_size(T a, T b) {
  return (a + b).size();  // undecided: a result that is no T
}
template <typename T>
concept AddablePlain = std::copyable<T> && requires(T a, T b) { a + b; };
template <typename T>
  requires AddablePlain<T>
constexpr int add_size_plain(T a, T b) {
  return (a + b).size();  // undecided: no result type
}
}  // namespace ops

// The library's arrow gets its codomain only from its own call's result: a
// result constraint on another call, of another function or of another
// parameter's arrow, does not give it one.
template <class G>
typename G::Codomain probe_codomain(G);
template <class F>
concept Weird = requires(F f, typename F::Domain d) {
  f(d);
  { probe_codomain(f) } -> std::same_as<typename F::Codomain>;
};
template <Weird F>
constexpr typename F::Codomain run_weird(F f, typename F::Domain d) {
  return f(d);  // undecided: f(d) has no result type
}
template <class F, class G>
concept Crossed =
    requires(F f, typename F::Domain d, G g, typename G::Domain e) {
      g(e);
      { f(d) } -> std::same_as<typename G::Codomain>;
    };
template <class F, class G>
  requires Crossed<F, G>
constexpr typename G::Codomain run_crossed(G g, typename G::Domain e) {
  return g(e);  // undecided: g(e) has no result type
}

// A negated requires-expression and a negated concept of the standard in a
// callee: each holds at the archetype, which has only what is promised, and
// fails at a model with more (int, a type with size()).
template <std::regular T>
  requires(!requires(T x) { x.size(); })
constexpr int k(T) {
  return 0;
}
template <std::regular T>
  requires requires(T x) { x.size(); }
constexpr std::array<int, 1> k(T) {
  return {0};
}
template <std::regular T>
constexpr int use_k(T x) {
  return k(x) + 1;  // undecided: a callee asks a negated constraint
}
template <std::regular T>
  requires(!std::integral<T>)
constexpr int kint(T) {
  return 0;
}
template <std::integral T>
constexpr std::array<int, 1> kint(T) {
  return {0};
}
template <std::regular T>
constexpr int use_kint(T x) {
  return kint(x) + 1;  // undecided: a callee asks a negated constraint
}

// A negated law named through a using-declaration.
namespace lib {
template <class T>
inline constexpr bool idem_u = false;
}  // namespace lib
using lib::idem_u;
template <class T>
concept NotIdemU = requires { requires !idem_u<T>; };
template <std::regular T>
  requires NotIdemU<T>
constexpr int hu(T) {
  return 0;
}
template <std::regular T>
  requires lib::idem_u<T>
constexpr std::array<int, 1> hu(T) {
  return {0};
}
template <std::regular T>
constexpr int use_hu(T x) {
  return hu(x) + 1;  // undecided: a callee asks a negated constraint
}

// A negated concept of the standard in a callee counts: it holds at the
// archetype and fails at a model with more.  Through a class's parameter, a
// local type, a type an archetype hands out (bool from ==), and a count.
template <class T>
struct Disp {
  template <class U>
    requires(!std::integral<T>)
  static constexpr int g(U) {
    return 0;
  }
  template <class U>
    requires std::integral<T>
  static constexpr std::array<int, 1> g(U) {
    return {0};
  }
};
template <std::regular T>
constexpr int use_disp(T) {
  return Disp<T>::g(0) + 1;  // undecided: a callee asks a negated constraint
}
template <class H>
  requires(!std::totally_ordered<decltype(H::t)>)
constexpr int ks(H) {
  return 0;
}
template <class H>
  requires std::totally_ordered<decltype(H::t)>
constexpr std::array<int, 1> ks(H) {
  return {0};
}
template <std::regular T>
constexpr int use_ks(T x) {
  struct Holder {
    T t;
  };
  return ks(Holder{x}) + 1;  // undecided: a callee asks a negated constraint
}
struct MyBool {
  bool v;
};
template <class B>
  requires(!std::same_as<B, MyBool>)
constexpr int tb(B) {
  return 0;
}
// Admitted (#1250): the equation fixes B to MyBool, its only instance.
template <class B>
  requires std::same_as<B, MyBool>
constexpr std::array<int, 1> tb(B) {
  return {0};
}
template <std::equality_comparable T>
constexpr int use_tb(T a) {
  return tb(a == a) + 1;  // undecided: a callee asks a negated constraint
}
template <std::unsigned_integral N>
  requires(!std::same_as<N, unsigned>)
constexpr int cw(N) {
  return 0;
}
template <std::unsigned_integral N>
  requires std::same_as<N, unsigned>
constexpr std::array<int, 1> cw(N) {
  return {0};
}
template <std::unsigned_integral N>
constexpr int use_cw(N n) {
  return cw(n) + 1;  // undecided: an overloaded name with an integer parameter (#1250)
}
template <std::unsigned_integral N>
constexpr int use_cw(N, N) {  // the name overloaded
  return 0;
}
// The same through an overloaded name at a parameter that is no integer:
// use_cw is undecided first as an overloaded name with an integer parameter
// (#1250), so this keeps the negation's reading on the call form covered.
template <std::regular T>
constexpr int use_tbo(T a) {
  return tb(a == a) + 1;  // undecided: a callee asks a negated constraint
}
constexpr int use_tbo(int, int) { return 0; }  // the name overloaded
// The caller states the callee's negation at the same parameter, and the
// negation still counts: the deduced argument need not be the caller's
// (N = const bool drops its const by value), and the check does not follow
// the arguments' provenance.  Undecided.
template <std::unsigned_integral N>
  requires(!std::same_as<N, bool>)
constexpr int ce(N) {
  return 0;
}
template <std::unsigned_integral N>
  requires(!std::same_as<N, bool>)
constexpr int use_ce(N n) {
  return ce(n) + 1;  // undecided: a callee asks a negated constraint
}

// A sized range's size is a std::size_t, as the count's archetype is, and
// comes from elsewhere: the caller's negation says nothing of it.  Undecided.
template <class M>
  requires(!std::same_as<M, bool>)
constexpr int cs(M) {
  return 0;
}
template <std::unsigned_integral N, std::ranges::sized_range R>
  requires(!std::same_as<N, bool>)
constexpr int use_cs(N, R r) {
  return cs(std::ranges::size(r)) + 1;  // undecided: a negated constraint
}
// A negation reached through a concept's argument, C<M&>.  Undecided.
template <class X>
concept NB = (!std::same_as<X, bool>);
template <class M>
  requires NB<M&>
constexpr int cr(M) {
  return 0;
}
template <std::unsigned_integral N>
  requires(!std::same_as<N, bool>)
constexpr int use_cr(N n) {
  return cr(n) + 1;  // undecided: a callee asks a negated constraint
}

// An equation between a slot (a parameter, a member type, a range's
// element type) and a type the reader does not classify: the slot is that
// type, spelled at the archetypes of the parameters it names, and the only
// instance to check.
template <typename F>
concept ExactArrow = requires(const F& f, const typename F::Domain& x) {
  typename F::Domain;
  typename F::Codomain;
  { f(x) } -> std::same_as<typename F::Codomain>;
};
template <ExactArrow F>
  requires std::same_as<typename F::Codomain, bool>
constexpr bool refuted(const F& f, const typename F::Domain& x) {
  return !f(x);  // admitted: the codomain is bool
}
template <ExactArrow F>
  requires std::same_as<typename F::Codomain, bool>
constexpr bool refuted_sum(const F& f, const typename F::Domain& x) {
  return !f(x + x);  // not admitted: the domain is a carrier, with no +
}
// A type naming parameters is fixed only where nothing in it selects by its
// arguments: the parameters under pointers, references, arrays and cv.
template <std::regular T, typename B>
  requires std::same_as<B, const T*>
constexpr T deref(B b) {
  return *b;  // admitted: B is const T*
}
template <typename B, std::regular T>
  requires std::same_as<B, const T*>
constexpr T deref_late(B b) {
  return *b;  // admitted: T is built before B
}
template <std::regular T, typename B>
  requires std::same_as<B, const T*>
constexpr T deref_sum(B b) {
  return *b + *b;  // not admitted: T is a carrier, with no +
}
template <typename B>
  requires std::same_as<B, B*>
constexpr int self_pointer(B) {  // undecided: the type names the parameter it fixes
  return 0;
}
// A class template may be specialised, and a trait selects: at the
// archetypes the type is not the one a real argument gives.
template <typename X>
struct Pick {
  X x;
};
template <>
struct Pick<int> {};
template <std::regular T, typename B>
  requires std::same_as<B, Pick<T>>
constexpr T first(B b) {
  return b.x;  // undecided: Pick<int> has no x
}
template <typename E, typename B>
  requires Mon<E> && std::same_as<B, std::conditional_t<std::is_class_v<carrier_t<E>>, int, carrier_t<E>>>
constexpr int selected(B) {  // undecided: a trait selects
  return 0;
}
template <std::ranges::input_range R>
  requires std::same_as<std::ranges::range_value_t<R>, int>
constexpr int total(R r) {
  int s = 0;
  for (int x : r) s += x;  // admitted: the elements are ints
  return s;
}
template <typename E, typename T>
  requires Mon<E> && std::same_as<E, int>
constexpr int fixed_twice(E) {  // undecided: E has an archetype and a type
  return 0;
}
// same_as is exact: T at remove_cvref_t<T> == int is int& for an lvalue,
// so the slot must be the parameter itself, also through a concept.
template <typename T>
  requires std::same_as<std::remove_cvref_t<T>, int>
constexpr int exact_only(T&&) {
  T x = 0;  // undecided: T may be int&
  return x;
}
template <typename T>
concept IsInt = std::same_as<std::remove_cvref_t<T>, int>;
template <IsInt T>
constexpr int exact_through(T&&) {
  T x = 0;  // undecided: through the concept, T may be int&
  return x;
}
template <typename E, typename T>
  requires Mon<E> && std::same_as<std::remove_cvref_t<T>, carrier_t<E>>
constexpr carrier_t<E> carried(T&& t) {
  T y = t;  // undecided: T may be a reference to the carrier
  return y;
}
// A member type of a decayed parameter is the parameter's own: only a class
// has members, and it decays to itself.
template <ExactArrow F>
  requires std::same_as<typename std::decay_t<F>::Codomain, bool>
constexpr bool refuted_decayed(const F& f, const typename F::Domain& x) {
  return !f(x);  // admitted
}
template <typename T>
  requires std::same_as<std::decay_t<T>, int>
constexpr int decayed_only(T&&) {
  T x = 0;  // undecided: T may be int&
  return x;
}
// A member type fixed to a class: the shape may read it through a
// presentation, which a class of the program may give.
struct Plain {};
template <ExactArrow F>
  requires std::same_as<typename F::Domain, Plain>
constexpr typename F::Codomain at_plain(const F& f, const typename F::Domain& x) {
  return f(x);  // undecided: Domain fixed to a class
}
template <ExactArrow F, typename T>
  requires std::same_as<T, Plain> && std::same_as<typename F::Domain, T>
constexpr typename F::Codomain at_plain_through(const F& f, const typename F::Domain& x) {
  return f(x);  // undecided: Domain fixed to a class through T
}
// A wrapper around a member type is not the member: remove_cvref_t of
// Codomain is bool where Codomain is bool&.
template <ExactArrow F>
  requires std::same_as<std::remove_cvref_t<typename F::Codomain>, bool>
constexpr bool member_wrapped(const F& f, const typename F::Domain& x) {
  typename F::Codomain y = !f(x);  // undecided: Codomain may be bool&
  return y;
}
template <ExactArrow F>
  requires std::same_as<const typename F::Codomain&, const bool&>
constexpr bool member_referenced(const F& f, const typename F::Domain& x) {
  typename F::Codomain y = !f(x);  // undecided: Codomain may be const bool
  return y;
}
// Through a concept's mapping: U is T&, not T.
template <typename U>
concept IsIntExactly = std::same_as<U, int>;
template <typename T>
  requires IsIntExactly<T&>
constexpr int mapped_ref(T) {  // undecided: the mapping is not exact
  return 0;
}
// A member type an equation class fixes: its owner is read through it, and
// F = const G or G& meets the same constraints, unchecked.
template <typename F>
concept CvArrow = ExactArrow<std::remove_cvref_t<F>>;
template <typename F>
struct Held {
  F f;
};
template <CvArrow F, typename T>
  requires std::same_as<typename std::remove_cvref_t<F>::Codomain, T> && std::same_as<T, bool>
constexpr Held<F> held_through(F f) {
  return {std::move(f)};  // undecided: F = G& would fail
}
// A foundational concept at a wrapped parameter holds of its unqualified
// type only: T may be int&.
template <typename T>
  requires std::semiregular<std::remove_cvref_t<T>>
constexpr int reassigned(T&&) {
  T x{};  // undecided: no value-initialised int&
  (void)x;
  return 0;
}
// A result bound to a wrapper around the codomain is not the codomain.
template <typename F>
concept BoundArrow = requires(const F& f, const typename F::Domain& x) {
  typename F::Domain;
  typename F::Codomain;
  { f(x) } -> std::same_as<std::remove_cvref_t<typename F::Codomain>>;
};
template <BoundArrow F>
constexpr typename F::Codomain cod_bound(const F& f, const typename F::Domain& x) {
  typename F::Codomain y = f(x);  // undecided: the result's type is not read
  return y;
}
// A result promised only convertible_to<T>, kept in a helper the body
// calls: late, though not in the checked body.
template <typename F, typename X>
constexpr bool kept(const F& f, const X& a) {
  auto r = f(a);
  (void)r;
  return true;
}
template <MemberArrow F>
constexpr bool images_agree(const F& f, const typename F::Domain& x) {
  return kept(f, x);  // undecided: late in kept
}
// A fixed parameter named by another constraint's carrier.
struct Zero {
  constexpr int operator()() const { return 0; }
};
template <typename E, typename T>
  requires std::same_as<E, Zero> && std::same_as<T, carrier_t<E>>
constexpr T zero_from(E e) {
  return e();  // undecided: E is fixed, its carrier is not a fresh one
}

// A negated callee reached through a helper the body instantiates: at the
// archetype the helper picks the negated overload, at MyBool2 the other.
struct MyBool2 {
  bool v;
};
template <class B>
  requires(!std::same_as<B, MyBool2>)
constexpr int tb2(B) {
  return 0;
}
// Admitted: the equation fixes B to MyBool2, its only instance.
template <class B>
  requires std::same_as<B, MyBool2>
constexpr std::array<int, 1> tb2(B) {
  return {0};
}
template <class X>
constexpr int via_helper(X x) {
  return tb2(x) + 1;  // undecided: a callee asks a negated constraint
}
template <std::regular T>
constexpr int use_via_helper(T a) {
  return via_helper(a);  // undecided: so does the helper's, use_via_helper(MyBool2{}) fails
}
// A range and a count reached through decay_t: it holds of another type
// than the parameter (an array's, a function's).
template <typename R>
  requires std::ranges::input_range<std::decay_t<R>>
constexpr auto n_of(const R& r) {
  return std::ranges::distance(r);  // undecided: decay_t<R> is not R
}
template <typename N>
  requires std::unsigned_integral<std::decay_t<N>>
constexpr N count_through(N n) {
  N m{};  // undecided: decay_t<N> is not N
  return n + m;
}
// Through remove_cvref_t: the check quantifies over Jlt's types, which are
// values, so F is never G& or const G and CvArrow<F> is ExactArrow<F>.
// Admitted.
template <CvArrow F>
constexpr Held<F> held_plain(F f) {
  return {std::move(f)};
}
// An overloaded name with an integer parameter: no address to probe every
// integer type with, so one type would be checked.
template <std::unsigned_integral N>
constexpr int ovl_count(N n) {
  return static_cast<int>(n);  // undecided: overloaded, one type checked
}
constexpr int ovl_count(double) { return 0; }

// An arrow called at its domain's representative, as the library's IsArrow
// asks: an object no one type is, a label such as Subobjects<T, L>, has a
// representative of its own (archetype), and the arrow takes that.
template <typename C>
struct archetype {
  using type = C;
};
template <typename C>
  requires requires { typename C::archetype; }
struct archetype<C> {
  using type = typename C::archetype;
};
template <typename F>
concept RepArrow = requires(const F& f, const typename archetype<typename F::Domain>::type& x) {
  typename F::Domain;
  typename F::Codomain;
  { f(x) } -> std::same_as<typename F::Codomain>;
};
template <RepArrow F>
constexpr typename F::Codomain at_representative(
    const F& f, const typename archetype<typename F::Domain>::type& x) {
  return f(x);  // admitted
}
template <RepArrow F>
constexpr typename F::Codomain at_domain(const F& f, const typename F::Domain& d) {
  return f(d);  // not admitted: an arrow on a label takes its representative
}

// Where the representative is the domain (a value type): an overload set on
// both is ambiguous there, so the body is checked at both models.  The two
// overloads themselves are undecided: a call of either is ambiguous there.
template <RepArrow F>
constexpr int at(const F&, const typename F::Domain&) {
  return 0;
}
template <RepArrow F>
constexpr int at(const F&, const typename archetype<typename F::Domain>::type&) {
  return 1;
}
template <RepArrow F>
constexpr int probe(const F& f, const typename archetype<typename F::Domain>::type& x) {
  return at(f, x);  // not admitted: ambiguous where the representative is the domain
}
// An equation fixing a parameter to a type no Jlt instantiation has, or to
// two types: undecided, not a refusal for no instance.
template <class T>
  requires std::same_as<T, const int>
constexpr int const_fixed(T x) {
  T y = x;
  y = 1;  // undecided: T = const int is no Jlt instantiation
  return y;
}
template <class T>
  requires std::same_as<T, bool> && std::same_as<T, int>
constexpr int contradictory(T x) {
  return x;  // undecided: two types for one slot
}

// A converts_to result initialising a declared member by copy, as a
// declared variable: admitted.
template <class F>
struct Applied {
  F f;
  typename F::Domain x;
  typename F::Codomain y = f(x);
};
template <MemberArrow F>
constexpr typename F::Codomain applied_held(const F& f, typename F::Domain x) {
  return Applied<F>{f, x}.y;  // admitted
}

// A converts_to result bound to a reference, or converted to another type:
// at a real arrow returning C& an rvalue reference does not bind.  Not
// admitted.
template <MemberArrow F>
constexpr int bound_ref(const F& f, typename F::Domain x) {
  typename F::Codomain&& y = f(x);  // not admitted: a reference is no declared T
  (void)y;
  return 0;
}

// Returned as another type than the one promised, a const T&: it binds
// through operator const T&, which a real type may delete.  Not admitted.
template <MemberArrow F>
constexpr const typename F::Codomain& returned_ref(const F& f, typename F::Domain x) {
  return f(x);  // not admitted: const T& is no declared T
}

// A C-style cast to T is static_cast<T>, which convertible_to promises.
template <MemberArrow F>
constexpr typename F::Codomain c_cast(const F& f, typename F::Domain x) {
  const typename F::Codomain y = (typename F::Codomain)f(x);  // admitted
  return y;
}

// A domain stated to be a value object, its own representative
// (IsValueObject): the arrow may be called at a value of it.  Admitted.
template <RepArrow F>
  requires std::same_as<typename archetype<typename F::Domain>::type, typename F::Domain>
constexpr typename F::Codomain at_value_domain(const F& f, const typename F::Domain& d) {
  return f(d);  // admitted
}

// A domain joined by an equation to a value object is one: one type, one
// representative.  Admitted.
template <RepArrow F, RepArrow G>
  requires std::same_as<typename F::Domain, typename G::Domain> &&
           std::same_as<typename archetype<typename F::Domain>::type, typename F::Domain>
constexpr typename G::Codomain at_joined_value(const F& f, const G& g,
                                               const typename F::Domain& d) {
  (void)f(d);
  return g(d);  // admitted
}

// A value object stated under a disjunction is no fact: undecided.
template <RepArrow F>
  requires(std::same_as<typename archetype<typename F::Domain>::type, typename F::Domain> ||
           std::same_as<typename F::Domain, int>)
constexpr typename F::Codomain value_or_int(const F& f, const typename F::Domain& d) {
  return f(d);  // undecided
}


// ---- An arrow between plain carriers: a required call at a value of a
// parameter that is a carrier itself (copyable and no more), by a
// constructed parameter, F{}(a), or by a variable, f(a).  The kernel's own
// form of a required call.
template <typename F, typename T>
concept Endo = std::copyable<T> && requires(T a) {
  { F{}(a) } -> std::same_as<T>;
};
template <typename F, typename T>
  requires Endo<F, T>
constexpr T endo_twice(T x) {
  return F{}(F{}(x));  // admitted
}
// The body compares two values of T, which Endo does not name.
template <typename F, typename T>
  requires Endo<F, T>
constexpr bool endo_fixes(T x) {
  return F{}(x) == x;  // not admitted
}
template <typename F, typename T>
concept EndoVar = std::copyable<T> && requires(F f, T a) {
  { f(a) } -> std::same_as<T>;
};
template <typename F, typename T>
  requires EndoVar<F, T>
constexpr T endo_var(F f, T x) {
  return f(f(x));  // admitted
}
// Two arrows on one carrier are two types: a law of (F, G) is not a law of
// (G, F), so the second function, which needs it, is not admitted.
template <typename F, typename G, typename T>
constexpr bool undoes_first = false;
template <typename F, typename G, typename T>
concept Undo = Endo<F, T> && Endo<G, T> && undoes_first<F, G, T>;
template <typename F, typename G, typename T>
  requires Undo<F, G, T>
constexpr T undo_once(T x) {
  return G{}(F{}(x));  // admitted
}
template <typename F, typename G, typename T>
  requires Undo<F, G, T>
constexpr T undo_swapped(T x) {
  return undo_once<G, F, T>(x);  // not admitted: Undo<G, F, T> is not given
}
// Near-misses, each undecided.  No result type: the arrow has no codomain.
template <typename F, typename T>
concept EndoBare = std::copyable<T> && requires(T a) { F{}(a); };
template <typename F, typename T>
  requires EndoBare<F, T>
constexpr T endo_bare(T x) {
  F{}(x);
  return x;
}
// Two arguments: an operation, which this rule does not read.
template <typename F, typename T>
concept Binary = std::copyable<T> && requires(T a, T b) {
  { F{}(a, b) } -> std::same_as<T>;
};
template <typename F, typename T>
  requires Binary<F, T>
constexpr T binary_once(T x) {
  return F{}(x, x);
}
// Nothing says T is a carrier.
template <typename F, typename T>
concept EndoLoose = requires(T a) {
  { F{}(a) } -> std::same_as<T>;
};
template <typename F, typename T>
  requires EndoLoose<F, T>
constexpr T endo_loose(T x) {
  return F{}(x);
}
// T is a count, not a plain carrier.
template <typename F, typename T>
concept EndoCount = std::unsigned_integral<T> && requires(T a) {
  { F{}(a) } -> std::same_as<T>;
};
template <typename F, typename T>
  requires EndoCount<F, T>
constexpr T endo_count(T x) {
  return F{}(x);
}
// One constructed parameter called at two types.
template <typename F, typename T, typename U>
concept EndoTwice = std::copyable<T> && std::copyable<U> && requires(T a, U b) {
  { F{}(a) } -> std::same_as<T>;
  { F{}(b) } -> std::same_as<U>;
};
template <typename F, typename T, typename U>
  requires EndoTwice<F, T, U>
constexpr T endo_two_types(T x, U) {
  return F{}(x);
}
// One constructed parameter read as a unit and as an arrow.
template <typename F, typename T>
concept UnitAndArrow = std::copyable<T> && requires(T a) {
  { F{}() } -> std::same_as<T>;
  { F{}(a) } -> std::same_as<T>;
};
template <typename F, typename T>
  requires UnitAndArrow<F, T>
constexpr T unit_and_arrow(T x) {
  return F{}(x);
}

// ---- An associated type read as an unknown type of its own: called as an
// arrow, other_of<F>::type{}(a), and a side of an equation with a parameter
// or with another associated type.  The translation gives it a type
// parameter, and its equations to the unifier.
template <typename F>
struct other_of {};
template <typename F>
using other = typename other_of<F>::type;
// F and its other are arrows on T, and the other of the other is F.
template <typename F, typename T>
concept Mated = std::copyable<T> && std::same_as<other<other<F>>, F> && requires(T a) {
  { F{}(a) } -> std::same_as<T>;
  { other<F>{}(a) } -> std::same_as<T>;
};
// The other is F itself.
template <typename F, typename T>
concept SelfMated = Mated<F, T> && std::same_as<other<F>, F>;
template <typename F, typename T>
  requires Mated<F, T>
constexpr T forth_and_back(T x) {
  return other<F>{}(F{}(x));  // admitted
}
// The other of a mated arrow is mated: its other is F.
template <typename F, typename T>
  requires Mated<F, T>
constexpr T back_and_forth(T x) {
  return forth_and_back<other<F>, T>(x);  // admitted
}
template <typename F, typename T>
  requires SelfMated<F, T>
constexpr T self_twice(T x) {
  return F{}(F{}(x));  // admitted
}
// Under SelfMated the other is F, so it may stand where F is asked.
template <typename F, typename T>
  requires SelfMated<F, T>
constexpr T self_by_other(T x) {
  return self_twice<other<F>, T>(x);  // admitted
}
// Mated does not say that the other is F: SelfMated is not given.
template <typename F, typename T>
  requires Mated<F, T>
constexpr T assumes_self(T x) {
  return self_twice<F, T>(x);  // not admitted
}
// Near-misses, each undecided.  The other is called, with no result type.
template <typename F, typename T>
concept OtherBare = std::copyable<T> && requires(T a) {
  { F{}(a) } -> std::same_as<T>;
  other<F>{}(a);
};
template <typename F, typename T>
  requires OtherBare<F, T>
constexpr T other_bare(T x) {
  other<F>{}(x);
  return x;
}
// The other of the other is named, and nothing says what the other is.
template <typename F, typename T>
concept OtherUnread = std::copyable<T> && std::same_as<other<other<F>>, F> && requires(T a) {
  { F{}(a) } -> std::same_as<T>;
};
template <typename F, typename T>
  requires OtherUnread<F, T>
constexpr T other_unread(T x) {
  return F{}(x);
}
// An equation between two arrows of different ends.
template <typename F, typename T, typename U>
concept OtherEnds = std::copyable<T> && std::copyable<U> && std::same_as<other<F>, F> &&
                    requires(T a, U b) {
                      { F{}(a) } -> std::same_as<T>;
                      { other<F>{}(b) } -> std::same_as<U>;
                    };
template <typename F, typename T, typename U>
  requires OtherEnds<F, T, U>
constexpr T other_ends(T x, U) {
  return F{}(x);
}
// An equation joining the other with a count.
template <typename F, typename T, typename U>
concept OtherCount = std::unsigned_integral<T> && std::copyable<U> &&
                     std::same_as<other<F>, T> && requires(U a) {
                       { F{}(a) } -> std::same_as<U>;
                     };
template <typename F, typename T, typename U>
  requires OtherCount<F, T, U>
constexpr T other_count(T x, U) {
  return x;
}
// 12. Required operators (#1224): an operator a shape asks of values of a
// plain parameter is declared at the parameter's archetype, and no other.
template <typename T>
concept HasBitFlip = std::copyable<T> && requires(T a) {
  { ~a } -> std::same_as<T>;
};
template <HasBitFlip T>
constexpr T flipped(T x) {
  return ~x;  // admitted
}
template <HasBitFlip T>
constexpr T flipped_twice(T x) {
  return ~~x;  // admitted: the result is a T
}
template <HasBitFlip T>
constexpr T negated(T x) {
  return -x;  // not admitted: the shape names ~, not -
}
template <HasBitFlip T>
constexpr bool truthy(T x) {
  return !x;  // not admitted: nor !
}
// The requirement alone makes the parameter a carrier: no copyable beside it.
template <typename T>
concept HasMinus = requires(T a) {
  { -a } -> std::same_as<T>;
};
template <HasMinus T>
constexpr T minus(T x) {
  return -x;  // admitted
}
// An operator of two operands.
template <typename T>
concept HasPlus = requires(T a, T b) {
  { a + b } -> std::same_as<T>;
};
template <HasPlus T>
constexpr T plus_twice(T x) {
  return x + x + x;  // admitted
}
template <HasPlus T>
constexpr T plus_one(T x) {
  return x + 1;  // not admitted: a T and a literal
}
template <HasPlus T>
constexpr T minus_binary(T x) {
  return x - x;  // not admitted
}
// A result that only converts to T (Jlt's sugar): used at T at once.
template <typename T>
concept HasMeet = requires(T a, T b) {
  { a & b } -> std::convertible_to<T>;
};
template <HasMeet T>
constexpr T meet(T x, T y) {
  return x & y;  // admitted: converted by the return
}
template <HasMeet T>
constexpr T meet_three(T x, T y, T z) {
  return (x & y) & z;  // not admitted: the result used before it converts
}
// A truth value as the result.
template <typename T>
concept HasNot = requires(T a) {
  { !a } -> std::same_as<bool>;
};
template <HasNot T>
constexpr bool is_false(T x) {
  return !x;  // admitted
}
template <HasNot T>
constexpr T not_a_value(T x) {
  return !x;  // not admitted: a bool is no T
}
// Two shapes, two operators, one parameter.
template <typename T>
  requires HasBitFlip<T> && HasPlus<T>
constexpr T twos_complement(T x, T one) {
  return ~x + one;  // admitted
}
// Undecided: no result type; an operand that is no parameter; a result
// that names a parameter and is none; an operator no rule reads.
template <typename T>
concept BareFlip = requires(T a) { ~a; };
template <BareFlip T>
constexpr void bare_flip(T x) {
  (void)~x;  // undecided
}
template <typename T>
concept PlusLiteral = requires(T a) {
  { a + 1 } -> std::same_as<T>;
};
template <PlusLiteral T>
constexpr T plus_literal(T x) {
  return x + 1;  // undecided
}
template <typename T>
concept PlusToInt = requires(T a, T b) {
  { a + b } -> std::same_as<int>;
};
template <PlusToInt T>
constexpr int plus_to_int(T x) {
  return x + x;  // admitted: a result that names no parameter is that type
}
template <typename T>
concept PlusToPointer = requires(T a, T b) {
  { a + b } -> std::same_as<T*>;
};
template <PlusToPointer T>
constexpr T* plus_to_pointer(T x) {
  return x + x;  // undecided
}
template <typename T>
concept HasShift = requires(T a, T b) {
  { a << b } -> std::same_as<T>;
};
template <HasShift T>
constexpr T shifted(T x) {
  return x << x;  // undecided
}
// A count has the operators of its own type: nothing is declared.  Admitted.
template <std::unsigned_integral T>
  requires HasBitFlip<T>
constexpr T flipped_count(T x) {
  return ~x;  // admitted
}

// 13. Required comparisons (#1224): their result is the truth value, bool
// itself or the member of a shape's argument that is bool (typename L::Ω at
// a logic that names no parameter).
struct TwoValued {
  using Ω = bool;
};
struct ManyValued {
  using Ω = int;
};
template <typename T, typename L = TwoValued>
concept HasLess = requires(const T a, const T b) {
  { a < b } -> std::same_as<typename L::Ω>;
};
template <HasLess T>
constexpr T lesser(T x, T y) {
  return y < x ? y : x;  // admitted
}
template <HasLess T>
constexpr T greater_of(T x, T y) {
  return y > x ? y : x;  // not admitted: the shape names <, not >
}
template <HasLess T>
constexpr bool equal_by_less(T x, T y) {
  return x == y;  // not admitted: nor ==
}
template <typename T>
concept HasEqual = requires(T a, T b) {
  { a == b } -> std::convertible_to<bool>;
};
template <HasEqual T>
constexpr bool differ(T x, T y) {
  return x != y;  // not admitted: the shape names ==, not !=
}
template <typename T>
concept HasEqualExact = requires(T a, T b) {
  { a == b } -> std::same_as<bool>;
};
template <HasEqualExact T>
constexpr bool differ_exact(T x, T y) {
  return x != y;  // not admitted: a type may declare != beside ==, otherwise
}
template <typename T>
concept HasBothEqual = requires(T a, T b) {
  { a == b } -> std::same_as<bool>;
  { a != b } -> std::same_as<bool>;
};
template <HasBothEqual T>
constexpr bool differ_named(T x, T y) {
  return x != y;  // admitted: the shape names !=
}
// Two parameters: the operands as the shape writes them, not exchanged.
template <typename A, typename B>
concept EqualAcross = requires(A a, B b) {
  { a == b } -> std::same_as<bool>;
};
template <typename A, typename B>
  requires EqualAcross<A, B>
constexpr bool equal_across(A a, B b) {
  return a == b;  // admitted
}
template <typename A, typename B>
  requires EqualAcross<A, B>
constexpr bool equal_across_back(A a, B b) {
  return b == a;  // not admitted: == with its operands exchanged
}
// With the standard's concept beside it: the carrier has == already.
template <std::equality_comparable T>
  requires HasEqual<T>
constexpr bool equal_twice(T x, T y) {
  return x == y;  // admitted
}
// A logic whose truth value is another type: that type.  One that is a
// parameter: undecided.
template <typename T>
  requires HasLess<T, ManyValued>
constexpr int less_many(T x, T y) {
  return x < y;  // admitted
}
template <typename T, typename L>
  requires HasLess<T, L>
constexpr typename L::Ω less_in(T x, T y, L) {
  return x < y;  // undecided
}

// 14. Operands of two parameters, and the three-way comparison (#1224).
template <typename S, typename V>
concept Scales = requires(S s, V v) {
  { s * v } -> std::same_as<V>;
};
template <typename S, typename V>
  requires Scales<S, V>
constexpr V scaled(S s, V v) {
  return s * (s * v);  // admitted
}
template <typename S, typename V>
  requires Scales<S, V>
constexpr V scaled_from_right(S s, V v) {
  return v * s;  // not admitted: the shape names s * v only
}
// <=> with its category.  What C++ rewrites from it, x < y, is not promised:
// a type may delete < beside <=>.
template <typename T>
concept HasOrder = requires(T a, T b) {
  { a <=> b } -> std::same_as<std::strong_ordering>;
};
template <HasOrder T>
constexpr bool before(T x, T y) {
  return (x <=> y) < 0;  // admitted
}
template <HasOrder T>
constexpr bool before_by_less(T x, T y) {
  return x < y;  // not admitted: the shape names <=>, not <
}
template <HasOrder T>
constexpr bool same_by_order(T x, T y) {
  return x == y;  // not admitted: <=> gives no ==
}
// The standard's concept at std::strong_ordering: <=> at that category, ==,
// and every comparison C++ rewrites from the two, which the concept asks.
template <std::three_way_comparable<std::strong_ordering> T>
constexpr bool strongly_before_stated(T x, T y) {
  const std::strong_ordering o = x <=> y;  // admitted
  return o < 0;
}
template <std::three_way_comparable<std::strong_ordering> T>
constexpr bool at_most_stated(T x, T y) {
  return x < y || x == y || y != x;  // admitted
}
// At a weaker category a type may give a stronger one: undecided.
template <std::three_way_comparable T>
constexpr bool at_most(T x, T y) {
  return x < y || x == y;  // undecided
}

// 15. The standard's transparent function objects are the operators
// (#1224): std::plus<>{}(a, b) is a + b, and is read as it.
template <typename T, typename Op>
concept ClosedUnder = requires(T a, T b) {
  { Op{}(a, b) } -> std::same_as<T>;
};
template <typename T>
  requires ClosedUnder<T, std::plus<>>
constexpr T added_by_operator(T x) {
  return x + x;  // admitted
}
template <typename T>
  requires ClosedUnder<T, std::plus<>>
constexpr T added_by_object(T x) {
  return std::plus<>{}(x, x);  // admitted
}
template <typename T>
  requires ClosedUnder<T, std::plus<>>
constexpr T subtracted_instead(T x) {
  return x - x;  // not admitted
}
template <typename T, typename Op>
concept ClosedUnderUnary = requires(T a) {
  { Op{}(a) } -> std::same_as<T>;
};
template <typename T>
  requires ClosedUnderUnary<T, std::negate<>>
constexpr T negated_by_object(T x) {
  return -x;  // admitted
}
// At a stated type the object converts its arguments: not the operator.
template <typename T>
  requires ClosedUnder<T, std::plus<T>>
constexpr T added_at_type(T x) {
  return x + x;  // undecided
}

// 16. A law at a signature, a carrier and its operation (#1224): the entry is
// declared at the archetype with that operation, and at no other.
template <typename T, typename Op>
constexpr bool associative_at = false;
template <typename T, typename Op>
concept SemigroupUnder = ClosedUnder<T, Op> && associative_at<T, Op>;
template <typename T>
  requires SemigroupUnder<T, std::plus<>>
constexpr T sum_of_three(T a, T b, T c) {
  return (a + b) + c;  // admitted
}
template <typename T>
  requires SemigroupUnder<T, std::plus<>>
constexpr T sum_of_four(T a, T b, T c, T d) {
  return sum_of_three(a, b, c) + d;  // admitted: the callee's law is stated
}
template <typename T>
  requires SemigroupUnder<T, std::multiplies<>>
constexpr T product_of_three(T a, T b, T c) {
  return (a * b) * c;  // admitted
}
template <typename T>
  requires SemigroupUnder<T, std::plus<>> && ClosedUnder<T, std::multiplies<>>
constexpr T product_under_plus(T a, T b, T c) {
  return product_of_three(a, b, c);  // not admitted: the law is at +, not ×
}

// 17. From the review of #1263.
// The object written out, not passed through a parameter of the shape.
template <typename T>
concept PlusDirect = requires(T a, T b) {
  { std::plus<>{}(a, b) } -> std::same_as<T>;
};
template <PlusDirect T>
constexpr T added_direct(T x) {
  return x + x;  // admitted
}
// A result that is a shape's own parameter, at a type that names none.
template <typename T, typename R>
concept PlusTo = requires(T a) {
  { a + a } -> std::same_as<R>;
};
template <typename T>
  requires PlusTo<T, int>
constexpr int plus_to(T x) {
  return x + x;  // admitted
}
// A law at a const carrier is another specialisation than the one the
// archetype gets: not read.
template <typename T>
  requires ClosedUnder<T, std::plus<>> && associative_at<const T, std::plus<>>
constexpr T sum_at_const(T a, T b, T c) {
  return (a + b) + c;  // undecided
}

// Alias, variable and class templates are judged at the archetypes too (the
// paper's admit, Section 4): each is instantiated there, a class with all its
// members.  Under a concept that grants +, a use of * is not admitted.
template <class T>
concept AddsTo = requires(const T a, const T b) {
  { a + b } -> std::same_as<T>;
};
template <AddsTo T>
using sum_type_t = decltype(std::declval<const T&>() + std::declval<const T&>());  // admitted
template <AddsTo T>
using product_type_t = decltype(std::declval<const T&>() * std::declval<const T&>());  // not admitted
template <AddsTo T>
inline constexpr bool sum_closed_v = std::same_as<sum_type_t<T>, T>;  // admitted
template <AddsTo T>
inline constexpr std::size_t product_size_v =
    sizeof(std::declval<const T&>() * std::declval<const T&>());  // not admitted
template <AddsTo T>
struct SumHolder {
  T a;
  constexpr T doubled() const { return a + a; }  // admitted
};
template <AddsTo T>
struct ProductHolder {
  T a;
  constexpr T squared() const { return a * a; }  // not admitted
};
// 18. A law alone constrains the parameter: in a constraint it is a predicate
// like a concept, with an empty record.  The archetype is a fresh carrier with
// the law declared and no operation.
template <typename R>
constexpr bool right_unique_at = false;
template <typename R>
  requires right_unique_at<R>
constexpr bool certified_function(const R&) {
  return true;  // admitted: the type is the certificate, the body reads it
}
template <typename R>
  requires right_unique_at<R>
constexpr R doubled_relation(R r) {
  return r + r;  // not admitted: the law grants no operation
}

// 19. A parameter met only inside a class template that constrains nothing:
// the class is used as written and the parameter is as free as when bare.
template <typename T>
struct Perhaps {
  T value;
  bool there;
};
template <typename T>
constexpr bool present(const Perhaps<T>& p) {
  return p.there;  // admitted: nothing of T is used
}
template <typename T>
constexpr T twice_present(const Perhaps<T>& p) {
  return p.value + p.value;  // not admitted: nothing grants T an operation
}
template <typename T>
constexpr bool has_size(const Perhaps<T>& p) {
  return p.value.size() > 0;  // not admitted: nothing grants T a member
}
template <typename A, typename B>
struct Both {
  A first;
  B second;
};
template <typename A, typename B>
constexpr B second_of(const Both<Perhaps<A>, B>& b) {
  return b.second;  // admitted: at any depth
}
template <typename A, typename B>
constexpr Both<B, A> swapped(const Both<A, B>& b) {
  return {b.second, b.first};  // admitted: the result's class constrains nothing
}
// 20. A negation among the conjuncts of a constraint, the template's own or
// one a class argument implies: an assumption that bounds the domain.  It
// grants no operation, and the compiler checks it at the archetype.
template <typename F>
  requires std::semiregular<F> && (!std::floating_point<F>)
struct Twofold {
  F val{};
  F der{};
};
template <typename F>
constexpr F primal(const Twofold<F>& d) {
  return d.val;  // admitted: the class's constraint, its negation passed over
}
template <typename F>
constexpr F primal_sum(const Twofold<F>& d) {
  return d.val + d.der;  // not admitted: neither constraint grants +
}
template <typename T>
concept Doubles = requires(T a) {
  { a + a } -> std::same_as<T>;
};
template <typename T>
concept Squares = requires(T a) {
  { a * a } -> std::same_as<T>;
};
template <typename T>
  requires Doubles<T> && (!Squares<T>)
constexpr T doubled_only(T a) {
  return a + a;  // admitted: the positive conjunct grants +
}
template <typename T>
  requires Doubles<T> && (!Squares<T>)
constexpr T squared_anyway(T a) {
  return a * a;  // not admitted: the negation grants nothing
}
template <typename T>
  requires Doubles<T> && (!Doubles<T>)
constexpr T never(T a) {
  return a;  // undecided: no type is in the domain, the archetype neither
}
template <typename T>
  requires(!right_unique_at<T>)
constexpr bool uncertified(const T&) {
  return true;  // admitted: the law is not declared at the archetype
}
template <typename T>
  requires(!Squares<T>)
constexpr bool unsquared(const T&) {
  return true;
}
template <typename T>
  requires Doubles<T> && (!Squares<T>)
constexpr bool asks_callee(const T& a) {
  return unsquared(a);  // undecided: the callee's negation is an obligation
}

static_assert(sum_closed_v<int> && product_size_v<int> == sizeof(int) &&
              SumHolder<int>{2}.doubled() == 4 && ProductHolder<int>{3}.squared() == 9);

}  // namespace jlt_listing
