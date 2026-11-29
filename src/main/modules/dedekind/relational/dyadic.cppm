/**
 * @file dedekind/relational/dyadic.cppm
 * @partition :dyadic
 * @brief Tarski's calculus of (dyadic) relations: converse R°, the relative
 *        product R;S, union/meet, the diagonal Δ, over Set<pair> --- the BASE
 *        partition of dedekind.relational.
 *
 * @copyright 2026 The Dedekind Authors
 * Licensed under the Apache License, Version 2.0.
 *
 * @section dyadic__The_Base
 * Every relation in Trsk is a @c Set<std::pair<A,B>> --- a dyad.  Tarski's
 * calculus of relations (Tarski 1941, "On the Calculus of Relations") is the
 * Boolean involutive monoid on that carrier: converse @f$R^{\circ}@f$
 * (@c converse / @c SwapPred), relative product @f$R;S@f$ (@c operator>> /
 * @c ComposePred), union @f$R\cup S@f$ (the set-grammar @c | / @c Join),
 * meet @f$R\cap S@f$ (@c operator& / @c RelAnd), the diagonal @f$\Delta@f$
 * (@c diag), and the derived @c reflexive / @c symmetric closures.  The
 * reflexive-transitive closure @f$R^{*}@f$ would be the Kleene star over
 * @f$(\cup,;)@f$ --- not yet a provided operator (@c >> is Boolean-middle only;
 * FIXME(#786)).
 *
 * These combinators moved DOWN out of @c order/halfspace.cppm (#792): they are
 * pure @c Set<pair> algebra with @b no ordering, so they belong below @c order.
 * The term grammar (projections, atoms, @c && / @c ||) lives in @c sets:terms;
 * @c order keeps the reading of order atoms as halfspaces and the relation
 * @b witnesses that need an order.
 *
 * @section dyadic__Base_Of_The_Others
 * @c :graph (graphs of arrows) and @c :tables (Codd's n-ary model) both build
 * on this base: @c :dyadic → (:graph, :tables).  A graph
 * @f$\Gamma_f=\{(a,f(a))\}@f$ is a dyad; and Codd's @c natural_join
 * @f$R_1\bowtie R_2@f$ IS the relative product @f$R_1;R_2@f$ with the pivot
 * retained (one @f$\exists@f$ apart from @c >>).
 *
 * @section dyadic__Seeded_Intentions
 * Two algebraic reframings are @b seeded here as dependency + intention, not
 * yet wired (deferred to the post-architecture algebraic phase):
 *   @li FIXME(#798): re-target @c :tables' @c natural_join onto
 *       @c operator>> so Codd's ⋈ is literally Tarski's ; (tagged vs. projected
 *       relative product).
 *   @li FIXME(#799): frame n-ary products as flat @c std::tuple
 * rather than nested @c std::pair (get / apply / structured bindings for free).
 *
 * @note These @c :dyadic symbols were @c dedekind::order on the halfspace; they
 * now live in the @c dedekind::relational namespace --- the module's OWN
 * namespace, so the symbols match the module.  The carrier they operate on
 * (@c Set<pair>) stays @c dedekind::sets::Set; relations simply @b are sets of
 * pairs.  Migration impact: @c converse / @c is_relation / @c reflexive /
 * @c symmetric / @c preimage take a @c Set argument, so they @b were
 * ADL-reachable from @c dedekind::sets and now need qualification or a @c
 * using; so do the infix operators @c >> / @c & (union is the set-grammar
 * @c |).  (Only @c graph ---
 * called on an @b arrow --- and the relation/function @b concepts never
 * ADL-reached
 * @c sets.)  A consumer that wants the bare forms brings them in with @c using
 * @c namespace @c dedekind::relational once; callers that spelled
 * @c dedekind::sets::converse / @c is_relation / @c ComposePred repoint to
 * @c dedekind::relational::.
 */
module;

#include <array>       // Laws: the four laws of an arrow, as a value
#include <concepts>    // std::same_as
#include <functional>  // std::less_equal: ≤ on 𝔹 as a set of pairs (witness)
#include <initializer_list>  // the laws a rule ranges over
#include <type_traits>       // std::remove_cvref_t (the factor-universe types)
#include <utility>           // std::pair

export module dedekind.relational:dyadic;

import dedekind.category; // IsSet, Boole
import dedekind.sets; // Comprehension<𝔸<std::pair<...>, L>, P> (:expressions)

namespace dedekind::relational {
// :sets
using dedekind::sets::Comprehension;  // the plain set over a universe
using dedekind::sets::𝔸;  // the declared-domain/codomain universal set

// ── The relation CORE (moved here from :sets/expressions, #792) ─────────────
// A relation is a downstream concept (category → sets → relational), so its
// TYPE and query surface belong in this module, not in :sets.  The carrier
// (@c Set<pair>) and the powerset stay in :sets; everything relation-specific
// lives here.

/**
 * @brief A Relation from A to B is a set of pairs: a subset of A × B.
 * @details ETCS reading: relations are subobjects of products.
 * @see Lambek and Scott @cite lambek1988introduction
 */
export template <typename T1, typename T2, typename L, typename P>
using Relation = Comprehension<𝔸<std::pair<T1, T2>, L>, P>;

/**
 * @brief A (set-level) Function is a Relation where each domain element maps
 * to exactly one codomain element.  The alias admits the same structure as a
 * Relation; functional totality and single-valuedness are enforced at the
 * call-site via witness elements.
 * @see Pierce @cite pierce1991basic
 */
export template <typename T1, typename T2, typename L, typename P>
using SetFunction = Relation<T1, T2, L, P>;

/**
 * @brief Concept: a set S whose ambient type is std::pair<T1,T2> is a valid
 *        binary relation on T1 and T2.
 *
 * @details @b A @b relation @b wears @b both @b arrow @b hats @b at @b once
 * (they are not rivals --- do not treat one as "the wrong reading"):
 *   @li as its characteristic function @f$\chi_R : A\times B \to \Omega@f$ it
 *       is a @b callable @c IsArrow (@c Domain @c = @c pair<A,B>, @c Codomain
 *       @c = @c Ω) --- this is what @c R(std::pair{a,b}) evaluates, and it is
 *       already an @c IsArrow today (the subobject-classifier reading);
 *   @li as @f$A \rightsquigarrow B@f$ it is an @b allegory @b arrow, composed
 * by the relative product @c >> and converse @c ° of this calculus. The
 * power-transpose adjunction @f$\Lambda R : A \to \mathcal{P}(B)@f$
 * (@c apply below) is the bridge: these are @b one @b datum viewed three ways.
 * A @c IsFunction (@c :graph) additionally collapses the @f$\mathcal{P}(B)@f$
 * fibre to a single value (a functional + entire relation), so it @b also reads
 * as the map @f$f : A \to B@f$ --- while remaining all of the above.
 *
 * @note This @b concept, @c IsRelation<S,T1,T2>, is Definition Trsk (§4)
 * made structural: a relation is an @b Lwv @b set @b object (@c IsSetObject,
 * @c :boundaries --- a subobject of a carrier with χ into a named Ω)
 * whose carrier is the product @c T1×T2 (@c IsProduct<Domain,T1,T2>, read
 * through the product's API, whatever spells it) and whose @b universe is
 * the product of the factor universes, @c 𝔸<T1×T2> @c ≅ @c 𝔸<T1> @c ×
 * @c 𝔸<T2> --- that last clause is what makes @c dom / @c cod below
 * projections (@c π_1 / @c π_2 of the universe leg) rather than
 * conventions.  It does @b not encode the arrow implications above: the chain
 * @c IsLinearOperator ⟹ @c IsFunction ⟹ @c IsRelation ⟹ @c IsArrow is a
 * @b conceptual reading, reified where needed through the @b graph adapter (a
 * function's @c graph IS the @c IsRelation / @c IsFunction), @b not by direct
 * concept subsumption --- @c IsEqualizer and the parallel-pair machinery stay
 * off the concept.
 *
 * The @b equalizer reading extends the same conceptual chain: a relation @c S
 * is a subobject of @c T1×T2, hence the equalizer of its classifier and @c ⊤
 * (@f$\{x \mid \chi_S(x) = \top\}@f$); a @b functional graph @f$\Gamma_f@f$ is
 * moreover the equalizer of the parallel pair @f$(f\circ\pi_A, \pi_B)@f$.  Like
 * the arrow chain, this is reified through the @b graph adapter
 * (@c category::IsEqualizer witnessed on @c graph(f) and on the affine
 * translation graph, @c algebra:halfspace_transport, #876), not baked into the
 * concept.
 */
export template <typename S, typename T1, typename T2>
concept IsRelation =
    dedekind::sets::IsSetObject<S> &&
    dedekind::category::IsProduct<typename S::Domain, T1, T2> &&
    dedekind::category::IsProduct<
        dedekind::sets::universe_t<S>,
        std::remove_cvref_t<𝔸<T1, typename S::logic_species>>,
        std::remove_cvref_t<𝔸<T2, typename S::logic_species>>>;

/**
 * @brief The @b declared domain of a relation @c R ⊆ A×B: the universal set
 *        @c 𝔸<A> over the first factor --- @c π₁'s codomain.
 *
 * @details A relation @b is a @c Set on the product carrier @c pair<A,B>, so
 * it @b is @c IsProduct and its projections fall out of the type: the factor
 * @b type @c A survives in @c R::Domain (@c pair<A,B>) even though the factor
 * @b set is not retained, so the @b declared domain @c 𝔸<A> is recoverable
 * total and free, with no @c ∃.  This is deliberately @b not the @b effective
 * domain @f$\{a \mid \exists b.\ R(a,b)\}@f$ (the @c π₁-image), which is a
 * separate existential carrying its own decidability certificate --- the Rice
 * wall stays quarantined to that one operation.
 */
export template <typename T1, typename T2, typename L, typename P, typename C>
constexpr auto dom(const Comprehension<𝔸<std::pair<T1, T2>, L, C>, P>& r) {
  // π_1 of the relation's UNIVERSE leg: 𝔸<A×B> ≅ 𝔸<A> × 𝔸<B>, so the declared
  // domain is read off the product, not restated; the logic rides along.
  return dedekind::category::π_1(universe(r));  // its component hook: ADL
}

/** @brief The @b declared codomain of a relation @c R ⊆ A×B: @c 𝔸<B>, the
 *         second factor (@c π₂'s codomain).  Dual to @c dom. */
export template <typename T1, typename T2, typename L, typename P, typename C>
constexpr auto cod(const Comprehension<𝔸<std::pair<T1, T2>, L, C>, P>& r) {
  return dedekind::category::π_2(universe(r));  // dual of dom
}

/**
 * @brief Relational @b application: the image of @c x under @c R, the fibre
 *        @f$\{b \in B \mid (x,b) \in R\}@f$ as a @c Set on the codomain.
 *
 * @details This is the @b power @b transpose @f$\Lambda R : A \to
 * \mathcal{P}(B)@f$ of Bird \& de~Moor @cite birddemoor1997aop --- the relation
 * read as a set-valued map --- and it is the form on which the optimisation
 * calculus is built: @c argmax is @f$\max R \cdot \Lambda F@f$ (§3.3 / §4).
 * The @b general form.  @c R IS-A relation (and @c IsFunction refines
 * @c IsRelation), so a @b functional @c R gives a @b singleton fibre --- the
 * value @c f(x) --- and a general relation the full image; the degenerate cases
 * fall out as the fibre's @b cardinality, with no special-casing (the
 * singleton-valued specialisation is a later overload gated on the functional
 * certificate).  The fibre is @b lazy and membership-testable
 * (@c apply(R,x)(b) is @c (x,b)∈R), so it types in for any relation and the
 * existential --- is it nonempty? what is its max? --- is deferred to whoever
 * reduces it.
 *
 * @deprecated (documentation-level; #840).  @c apply returns the fibre as a
 * @b capturing @b lambda, so its @c Set carries an @b opaque, @b anonymous,
 * @b non-@c equality_comparable predicate type: two @c apply results are never
 * type-equal and the @c Set cannot round-trip through @c as_relation.  Prefer
 * @c fibre(R,x) below --- it reifies the same fibre as the @b named
 * @c FibrePredicate (a stable, inspectable, @c GraphPredicate /
 * @c PreimagePredicate-style type).  @c apply is retained (no @c [[deprecated]]
 * attribute, to keep its existing call sites @c -Werror-clean) only for the
 * throw-away, reduce-it-now case.
 */
export template <typename T1, typename T2, typename L, typename P, typename C>
constexpr auto apply(const Comprehension<𝔸<std::pair<T1, T2>, L, C>, P>& r,
                     const T1& x) {
  auto fibre = [r, x](const T2& b) { return r(std::pair<T1, T2>{x, b}); };
  return Comprehension<𝔸<T2, L>, decltype(fibre)>{fibre};
}

/** @brief The reified fibre of a relation @c R at a point @c x: the predicate
 *  @f$b \mapsto (x,b)\in R@f$.  @b Named (the sibling of @c GraphPredicate /
 *  @c PreimagePredicate) so the fibre is stable and inspectable rather than a
 *  lambda blackbox (#840).
 *  @tparam Rel the relation.  @tparam T1 the point's carrier. */
export template <typename Rel, typename T1>
struct FibrePredicate {
  Rel relation;
  T1 point;
  // Available exactly when the relation and the point compare.
  friend constexpr bool operator==(const FibrePredicate&,
                                   const FibrePredicate&) = default;
  template <typename T2>
    requires std::invocable<const Rel&, std::pair<T1, T2>>
  constexpr auto operator()(const T2& b) const {
    return relation(std::pair<T1, T2>{point, b});
  }
};

/** @brief @c fibre(R, x) = the fibre @f$\{b \mid (x,b)\in R\}@f$ as a @b named
 *  comprehension --- the lambda-free sibling of @c apply (#840): the power
 *  transpose @f$\Lambda R : A \to \mathcal{P}(B)@f$ read as a first-class
 *  subobject. */
export template <typename T1, typename T2, typename L, typename P, typename C>
  requires std::invocable<const Comprehension<𝔸<std::pair<T1, T2>, L, C>, P>&,
                          std::pair<T1, T2>>
constexpr auto fibre(const Comprehension<𝔸<std::pair<T1, T2>, L, C>, P>& r,
                     const T1& x) {
  using Fib = FibrePredicate<Comprehension<𝔸<std::pair<T1, T2>, L, C>, P>, T1>;
  return Comprehension<𝔸<T2, L>, Fib>{Fib{r, x}};
}

/** @brief The relational IMAGE of a @b finite set of points, given as a pack:
 *  @f$R[\{x_0,\dots,x_n\}] = \bigcup_i \mathrm{fibre}(R, x_i)@f$ --- the power
 *  transpose extended from a point to a finite set, @b distributing over the
 *  join (image preserves unions, the left-adjoint law).  Point-free and
 *  @b lambda-free: the structural @c | union of the named point-fibres, with no
 *  enumeration carrier (@b no array, @b no @c ∃).  Probes only the given
 *  points, so it stays in the point-fibre's complexity class.
 *  @note A @b set-valued argument (@c fibre(R, S) for an intensional @c S) is
 *  the power-set-monad image, which needs a @c constexpr enumerable finite-set
 *  carrier --- @c FIXME(#691).  The pack is the honest finite instance. */
export template <typename T1, typename T2, typename L, typename P, typename C,
                 std::same_as<T1>... Xs>
  requires(sizeof...(Xs) >= 1)
constexpr auto fibre(const Comprehension<𝔸<std::pair<T1, T2>, L, C>, P>& r,
                     const T1& x0, const Xs&... xs) {
  return (fibre(r, x0) | ... | fibre(r, xs));
}

/**
 * @brief Point-wise single-valuedness witness for a set-function relation.
 *
 * If both y1 and y2 are related to x, they must be equal.  Computed in the
 * function's own species, not its base's tag.
 */
export template <typename T1, typename T2, typename L, typename P>
  requires requires(const T2& y) {
    {
      y == y
    } -> dedekind::category::LiftableInto<
        typename SetFunction<T1, T2, L, P>::logic_species>;
  }
constexpr auto is_single_valued_at(const SetFunction<T1, T2, L, P>& f,
                                   const T1& x, const T2& y1, const T2& y2) {
  using Lf = typename SetFunction<T1, T2, L, P>::logic_species;
  const auto m1 = f(x, y1);
  const auto m2 = f(x, y2);
  const auto both_related = Lf::AND(m1, m2);
  const auto equal_outputs = dedekind::category::lift_logic<Lf>(y1 == y2);
  // ((x,y1) ∈ f && (x,y2) ∈ f) => (y1 == y2)
  return Lf::OR(Lf::RFL(both_related), equal_outputs);
}

// ── Meet / join of relational PREDICATES (RelAnd / RelOr) ───────────────────
// The pointwise connectives of relational predicates belong to the term grammar
// (sets:terms); their names stay reachable here for the relation algebra.
export using dedekind::sets::RelAnd;
export using dedekind::sets::RelOr;

// Relation UNION at the SET level is the set-grammar join @c |: two relations
// over the same product are two @c Set<pair>, so @c r @c | @c s is their
// @c Join union (@c :sets, #365).  @c ; (@c >>) is the relation product
// and @c * (closure) is @c FIXME(#786).

// ── converse and the bracket-free relation query ───────────────────────────
/** @brief Pair-like carrier: both coordinates present --- the shape every
 *  relation (@c converse, @c reflexive, @c symmetric, @c is_relation) assumes.
 */
export template <typename D>
concept IsPairLike = requires(const D& d) {
  typename D::first_type;
  typename D::second_type;
  d.first;
  d.second;
};

/** @brief The pair @c (b, a) of a pair @c (a, b): the shape the converse
 *  reads its operand at. */
template <typename Pair>
using swapped_t =
    std::pair<typename Pair::second_type, typename Pair::first_type>;

/** @brief The swapped predicate for @c converse: @f$R^\smile(b,a) = R(a,b)@f$.
 */
export template <typename P>
struct SwapPred {
  using is_rel_predicate = void;
  P p;
  template <typename Pair>
    requires IsPairLike<Pair> && std::invocable<const P&, swapped_t<Pair>>
  constexpr auto operator()(const Pair& pr) const {
    return p(std::pair{pr.second, pr.first});
  }
};

/** @brief @c converse(R) --- the transpose @f$R^\smile \subseteq B \times A@f$
 *  of a relation @f$R \subseteq A \times B@f$ (Tarski's @f$R^\smile@f$).
 *  @details Generic over any set object on a pair carrier (a @c Set<pair,…>, a
 *  lattice node over relations, a comprehension): the transposed χ datum is
 *  the relation's @b classifier leg --- @c P for a @c Set, the node itself for
 *  a node.
 *  @tparam R an @c IsSetObject whose @c Domain is a pair @c A×B.
 *  @param r the relation.
 *  @return the relation @c Set<pair<B,A>, L, SwapPred<classifier>>. */
export template <typename R>
  requires dedekind::sets::IsSetObject<R> && IsPairLike<typename R::Domain>
constexpr auto converse(const R& r) {
  using A = typename R::Domain::first_type;
  using B = typename R::Domain::second_type;
  using L = typename R::logic_species;
  using X = std::remove_cvref_t<decltype(classifier(r))>;
  return Comprehension<𝔸<std::pair<B, A>, L>, SwapPred<X>>{
      SwapPred<X>{classifier(r)}};
}

/** @brief @c is_relation(R) --- the bracket-free query: @c R is a relation, an
 *  @c IsSet whose Domain is a product @f$A \times B@f$. */
export template <typename S>
consteval bool is_relation(const S&) {
  if constexpr (dedekind::category::HasDomain<S>)
    return dedekind::category::IsLSet<S> && IsPairLike<typename S::Domain>;
  else
    return false;  // no Domain: not a set, hence not a relation (total query)
}

// ── The relative product R;S over a Boolean intermediate ────────────────────
/** @brief The composed predicate for the relative product @f$R;S@f$ over a
 *  @b Boolean intermediate, the ∃-over-the-middle enumerated on @c {false,
 *  true}. */
export template <typename PR, typename PS, typename B>
struct ComposePred {
  PR r;
  PS s;
  template <typename Pair>
    requires IsPairLike<Pair> && std::constructible_from<B, bool> &&
             std::invocable<const PR&,
                            std::pair<typename Pair::first_type, B>> &&
             std::invocable<const PS&, std::pair<B, typename Pair::second_type>>
  constexpr bool operator()(const Pair& ac) const {
    return (r(std::pair{ac.first, B{false}}) &&
            s(std::pair{B{false}, ac.second})) ||
           (r(std::pair{ac.first, B{true}}) &&
            s(std::pair{B{true}, ac.second}));
  }
};

/** @brief @c R @c >> @c S --- the relative product of two relations over a
 *  @b Boolean intermediate, the ∃-over-the-middle enumerated on @c {false,
 *  true}.  A larger intermediate needs the finite-quotient handle (§3.1);
 *  there is deliberately no overload, so it is an honest compile error.
 *  FIXME(#795): generalise the intermediate beyond @c bool. */
export template <typename A, typename B, typename C, typename L, typename PR,
                 typename PS, typename CR, typename CS>
  requires std::same_as<B, bool>
constexpr auto operator>>(
    const Comprehension<𝔸<std::pair<A, B>, L, CR>, PR>& r,
    const Comprehension<𝔸<std::pair<B, C>, L, CS>, PS>& s) {
  return Comprehension<𝔸<std::pair<A, C>, L>, ComposePred<PR, PS, B>>{
      ComposePred<PR, PS, B>{r.predicate, s.predicate}};
}

// The finite-middle relative product (#795 --- the generalization of the
// Boolean-middle @c >> above to a bounded ℕ carrier) lives in @c :sequences
// (@c :relprod), not here: it reads the bound from an @c order-level half-space
// cut (which @c :relational, upstream of @c order, cannot see) and folds the
// @f$\exists@f$-over-the-middle with @c :sequences' own @c fold.

// ── Meet, the diagonal, reflexive / symmetric closures ─────────────────────
// (Union is the set-grammar @c |: see the note above @c SwapPred.)
/** @brief @c R @c & @c S --- the INTERSECTION (meet) of two relations over the
 *  same product, dual to the union @c | (@c Join): membership is both
 *  predicates (@c RelAnd).  The Boolean-lattice ∩ on relations. */
export template <typename A, typename B, typename L, typename PR, typename PS,
                 typename C, typename CU>
constexpr auto operator&(
    const Comprehension<𝔸<std::pair<A, B>, L, C>, PR>& r,
    const Comprehension<𝔸<std::pair<A, B>, L, CU>, PS>& s) {
  return Comprehension<𝔸<std::pair<A, B>, L>, RelAnd<PR, PS>>{
      RelAnd<PR, PS>{r.predicate, s.predicate}};
}

/** @brief The point-free composite meet @c R∩S @c = @c Δ† @c ∘ @c (R⊗S) @c ∘
 * @c Δ: copy the shared domain, run both legs in parallel, merge their codomain
 *         outputs where they agree.  The arrow-level (spider) realisation of
 * the relational intersection, whose @c (Copy,Merge) legs are certified by
 *         @c IsMeetAsRightAdjoint --- the same @c R∩S the extensional
 *         @c operator& above computes over @c Set<pair>, spelled point-free.
 *  @warning @b Not @b dispatch-safe as a glb (#950 review).  This is the meet
 *           composite @b by @b intent, but its @c requires clause gates only
 * the STRUCTURAL @c Δ⊣∧ shape via @c IsMeetAsRightAdjoint, which is
 *           deliberately true for @c Merge<A,Sup> (the JOIN) too.  So
 *           @c Intersect<R,S,Sup> is publicly constructible and computes a
 *           @b join under an intersection name.  glb-correctness is the
 * injected
 *           @c Meet's obligation, NOT something this composite discharges;
 *           closing it is deferred to #908 (reify predicate variance) plus the
 *           value-level product-order leg, FIXME(#946).  Do NOT branch dispatch
 *           on the mere existence of this type as if it guaranteed a meet.
 *  @tparam R the left leg @c X→Y.
 *  @tparam S the right leg @c X→Y (same domain and codomain as @c R).
 *  @tparam Meet the injected glb on the CODOMAIN @c Y, forwarded to @c Merge.
 *  @note @b Legs are @c X→Y, not endo (#954).  The @c Copy fans the shared
 *        DOMAIN @c X (@c Δ:X→X×X); the @c Merge glb lives on the shared
 *        CODOMAIN @c Y (@c Δ†:Y×Y→Y), where the two legs' outputs are met.  The
 *        composite is @c X→Y.  This types the @b relational / predicate meet
 *        @c R∩S directly: legs @c R,S:X→Ω, @c Merge @c = @c ∧ on @c Ω (a set
 *        @b is @c χ:X→Ω).  The endo case @c X=Y is the special case where
 *        @c Copy and @c Merge share the carrier; @c
 * Intersect<Identity,Identity> still collapses to the identity (idempotence @c
 * a∧a=a). */
export template <dedekind::category::IsArrow R, dedekind::category::IsArrow S,
                 typename Meet>
  requires std::same_as<dedekind::category::Dom<R>,
                        dedekind::category::Dom<S>> &&
           std::same_as<dedekind::category::Cod<R>,
                        dedekind::category::Cod<S>> &&
           dedekind::category::IsMeetAsRightAdjoint<
               dedekind::category::Copy<dedekind::category::Cod<R>>,
               dedekind::category::Merge<dedekind::category::Cod<R>, Meet>>
struct Intersect {
  using Domain = dedekind::category::Dom<R>;
  using Codomain = dedekind::category::Cod<R>;
  R r{};
  S s{};
  /** @brief The composite meet @c (R∩S)(a)=Δ†((R⊗S)(Δ(a))): copy the domain,
   *         run both legs, merge their codomain outputs where they agree.
   *  @param a the input value in @c X.
   *  @return @c R(a)⊓S(a) in @c Y, the injected glb of the two legs' outputs.
   *  @note The @c requires clause gates only the STRUCTURAL @c Δ⊣∧ shape on the
   *        codomain (crossed signatures + posetal carrier + definite variance).
   *        It does NOT certify that @c Meet is the glb rather than the lub;
   * that is the injected op's obligation (see @c IsMeetAsRightAdjoint),
   *        tightened later via #908 + the value-level product-order leg,
   *        FIXME(#946). */
  constexpr Codomain operator()(const Domain& a) const {
    using namespace dedekind::category;
    return Merge<Cod<R>, Meet>{}(Tensor<R, S>{r, s}(Copy<Domain>{}(a)));
  }
};

/** @brief The equality-of-coordinates predicate for the diagonal
 *  @f$\Delta = \{(a,a)\}@f$.  A plain @c std::equality_comparable check ---
 *  the diagonal is pure equality, no ordering, so it lives here at the base. */
export template <typename A>
struct DiagPred {
  using is_rel_predicate = void;
  constexpr bool operator()(const std::pair<A, A>& p) const {
    return p.first == p.second;
  }
};

/** @brief A binary predicate on @c A read at the pair @c ⟨a, b⟩: the other
 *  direction of the bridge a set over a product crosses (#1047), so
 *  @c std::less_equal<bool> is a set of pairs.  Named, so it carries @c op
 *  and the set inherits every law @c op has on @c A (the rules below). */
export template <typename Op>
struct PairwisePred {
  using is_rel_predicate = void;
  Op op;
  template <typename Pair>
    requires IsPairLike<Pair> &&
             std::invocable<const Op&, const typename Pair::first_type&,
                            const typename Pair::second_type&>
  constexpr auto operator()(const Pair& p) const {
    return op(p.first, p.second);
  }
};

/** @brief @c relation_of<A>(op): the relation @f$\{(a, b) \mid op(a, b)\}
 *  \subseteq A \times A@f$ of a binary predicate on @c A. */
export template <typename A, typename L = dedekind::category::Boole,
                 typename Op>
constexpr auto relation_of(Op op) {
  return Comprehension<𝔸<std::pair<A, A>, L>, PairwisePred<Op>>{
      PairwisePred<Op>{op}};
}

/** @brief The DIAGONAL (identity relation) @f$\Delta = \{(a,a)\}@f$ on a
 *  carrier @c A --- @c {π_1==π_2} --- the reflexive-closure unit and the @c 1
 * of the relation algebra. */
export template <typename A, dedekind::category::IsOckhamAlgebra L =
                                 dedekind::category::Boole>
  requires std::equality_comparable<A>
constexpr auto diag() {
  return Comprehension<𝔸<std::pair<A, A>, L>, DiagPred<A>>{DiagPred<A>{}};
}

/** @brief The coreflexive predicate for @f$\Delta_S = \{(x,x) \mid x \in S\}@f$
 *  --- the diagonal restricted to a unary set @c S (a @b partial identity): on
 *  the diagonal @b and in @c S.  Carries @c S by value so it stays inspectable
 *  (no lambda). */
export template <typename S>
struct CoreflexivePred {
  using is_rel_predicate = void;
  S s;
  /** @brief @f$x = y \wedge x \in S@f$ in the set's own logic: a Kleene
   *  @c S keeps @c Unknown and @c False (a @c bool cast would read
   *  @c Ternary::False, @c -1, as true). */
  template <typename A>
    requires std::invocable<const S&, const A&>
  constexpr auto operator()(const std::pair<A, A>& p) const {
    using L = typename S::logic_species;
    return L::AND(dedekind::category::lift_logic<L>(p.first == p.second),
                  dedekind::category::lift_logic<L>(s(p.first)));
  }
};

/** @brief @c diag(S) --- the coreflexive @f$\Delta_S = \{(x,x) \mid x \in
 *  S\}@f$, the partial identity on a unary set (Tarski's monotype).
 *  Generalizes the full diagonal (@c diag(𝔸<A>) recovers it) and is the
 *  restrictor for a relative product's endpoints, so a set pre-image is
 *  @f$\mathrm{dom}(R \mathbin{;} \mathrm{diag}(S))@f$ without leaving the
 *  point-free surface.
 *
 *  @note @b Linear-algebra @b incarnation: given a suitable domain/codomain
 *  --- a finite, indexable carrier @c A (a dimension @c D) and the logic
 *  semiring @c 𝔹 as scalar --- this coreflexive @b is a @b diagonal @b matrix
 *  @c dedekind::linear_algebra::Diagonal<D, χ_S>, whose diagonal rule is
 * exactly
 *  @c S's characteristic function (@c CoreflexivePred::s @b is the diagonal
 *  rule @c F, both point-free).  The full diagonal @c diag(𝔸<A>) is then the
 *  @c Identity<D> matrix.  So @c diag on the two surfaces is one
 * partial-identity operator.  FIXME(#873): the concrete @c coreflexive→Diagonal
 * bridge (needs the finite-carrier→dimension indexing). */
export template <typename S>
  requires dedekind::category::IsLSet<S>
constexpr auto diag(const S& s) {
  using A = typename S::Domain;
  using L = typename S::logic_species;
  return Comprehension<𝔸<std::pair<A, A>, L>, CoreflexivePred<S>>{
      CoreflexivePred<S>{s}};
}

/** @brief @c reflexive(R) = @c R @c | @c Δ --- the smallest reflexive relation
 *  containing an endorelation @c R (add the self-loops).  @c P is constrained
 * to a genuine pair-predicate (invocable on a carrier pair @f$\langle A,A
 * \rangle@f$) so a mis-typed @c R fails at the call, not deep inside the
 * union. */
export template <typename R>
  requires dedekind::sets::IsSetObject<R> && IsPairLike<typename R::Domain> &&
           std::same_as<typename R::Domain::first_type,
                        typename R::Domain::second_type>
constexpr auto reflexive(const R& r) {
  return r | diag<typename R::Domain::first_type, typename R::logic_species>();
}

/** @brief @c symmetric(R) = @c R @c | @c R° --- the smallest symmetric relation
 *  containing @c R (add the reversed edges; @c R° is the @c converse). */
export template <typename R>
  requires dedekind::sets::IsSetObject<R> && IsPairLike<typename R::Domain> &&
           std::same_as<typename R::Domain::first_type,
                        typename R::Domain::second_type>
constexpr auto symmetric(const R& r) {
  return r | converse(r);
}

// ── Textbook aliases (Listing 6 spellings) ──────────────────────────────────
// Thin forwarders so callers may spell the Tarski operators by their shorthand
// or (where a valid identifier glyph exists) their blackboard symbol.  converse
// has no glyph (@c † is not an identifier), so it takes @c conv / @c dagger;
// @c diag also answers to @c Δ.
export constexpr auto conv(const auto& r) { return converse(r); }
export constexpr auto dagger(const auto& r) { return converse(r); }
export constexpr auto refl(const auto& r) { return reflexive(r); }
export constexpr auto sym(const auto& r) { return symmetric(r); }
export constexpr auto Δ(const auto& s) { return diag(s); }

// ── Self-contained base witnesses (no order DSL) ────────────────────────────
// The rich witnesses (≤∘≤=≤ transitivity, reflexive(<), symmetric(<)) live in
// order/halfspace, which owns the π_1/π_2 projection DSL and now consumes these
// combinators by ADL.  Here we witness the base laws on Δ alone
// (self-contained, no external predicate): Δ is a relation; Δ° = Δ; Δ;Δ = Δ;
// reflexive(Δ)=Δ.
static_assert(is_relation(diag<bool>()), "Δ is a relation (IsSet on ×).");
static_assert(diag<bool>()(std::pair{true, true}), "Δ contains (a,a).");
static_assert(!diag<bool>()(std::pair{true, false}), "Δ excludes (a,b≠a).");
static_assert(converse(diag<bool>())(std::pair{true, true}),
              "Δ° = Δ: the diagonal is its own converse.");
static_assert((diag<bool>() >> diag<bool>())(std::pair{true, true}),
              "Δ;Δ = Δ: the diagonal is the ; unit.");
static_assert(!(diag<bool>() >> diag<bool>())(std::pair{true, false}),
              "Δ;Δ excludes off-diagonal.");
static_assert(reflexive(diag<bool>())(std::pair{false, false}),
              "reflexive(Δ) = Δ still contains the diagonal.");
static_assert(symmetric(diag<bool>())(std::pair{true, true}),
              "symmetric(Δ) = Δ ∪ Δ° = Δ.");
// Coreflexive Δ_S = diag(S): on the diagonal AND in S.  Δ_{{true}} restricts
// to the single self-loop (true, true).
static_assert(diag(dedekind::sets::η(true))(std::pair{true, true}),
              "Δ_S contains (x,x) for x ∈ S");
static_assert(!diag(dedekind::sets::η(true))(std::pair{false, false}),
              "Δ_S excludes (x,x) for x ∉ S");
static_assert(!diag(dedekind::sets::η(true))(std::pair{true, false}),
              "Δ_S excludes off-diagonal pairs");

// The relational diagonal is NOT the parallel product ⊗ (@c
// category::IsTensor). Δ is the coreflexive @c {(a,a)}: as an @c IsArrow it is
// the characteristic function @c χ:A×A→Ω (product Domain, but truth-valued
// NON-product Codomain), so it is a product-domain PREDICATE, not a pair→pair
// arrow.  This near-miss is the #952 dom/cod residual: no relational arrow is
// genuinely A×B→C×D.
static_assert(
    !dedekind::category::IsTensor<decltype(diag<bool>())>,
    "Δ is χ:A×A→Ω (product-domain predicate), NOT a pair→pair Tensor.");

// Nor is the relational Δ the COPY diagonal @c category::IsCopy (@c a↦(a,a),
// A→A×A): the copy has a PRODUCT Codomain, while Δ's Codomain is the truth
// object Ω.  The category copy Δ:A→A×A and this relational Δ={(a,a)} (the graph
// of @c id, @c a↦a) are DIFFERENT typed arrows sharing a glyph --- the
// diagonal-presentation smell, ties #873 (coreflexive↔diagonal matrix) / #952.
static_assert(
    !dedekind::category::IsCopy<decltype(diag<bool>())>,
    "relational Δ (χ:A×A→Ω) is NOT the copy diagonal Δ:A→A×A (IsCopy).");

// ── The laws of an arrow of Rel: sets of arrows, and the facts they are ──────
// ── declared (#1045) ─────────────────────────────────────────────────────────
/** @brief A law of an arrow of Rel, an inclusion: total @f$\Delta \le
 * R;R^\circ@f$, univalent @f$R^\circ;R \le \Delta@f$, injective @f$R;R^\circ
 * \le \Delta@f$, surjective @f$\Delta \le R^\circ;R@f$.  Each names the @b set
 * of the arrows with that law (@c 𝔸<Re> @c & @c Total<Re>{}, @c
 * relational:rows); a map is total and univalent, an isomorphism all four:
 * meets of those sets, with nothing of their own. */
export enum class Law : unsigned { Total, Univalent, Injective, Surjective };
export inline constexpr std::array<Law, 4> every_law{
    Law::Total, Law::Univalent, Law::Injective, Law::Surjective};

/** @brief The nodes of a relational term: its two leaves (the full relation,
 *  a comprehension) and the operations of the calculus.  @c RelExpr's
 *  @c Kind (@c relational:rows), and what the engine reads, free of the
 *  representation (a run-time node, a typed predicate). */
export enum class Node {
  Universe,
  Comprehension,
  Meet,
  Join,
  Not,
  Converse,
  Tensor,
  Compose,
  Sum
};

// The facts a law-set is DECLARED, theorems of the allegory (Freyd & Scedrov,
// Categories, Allegories, 2.1), from which every rule below follows: its
// closure under the monoidal operations, its variance in ⊆, its image under °.
// Declared, not derived: deciding them needs the inclusion calculus on
// universally quantified statements, where the normal form decides instances.
/** @brief Closure: the arrows with the law @c w form a sub-algebra under
 *  @c n.  Each of the four is closed under @c ; and @c ⊗.  The @c + of this
 *  calculus is the sum of two @b tables, @f$1 \to A + B@f$ (not the direct
 *  sum of arrows @f$1 + 1 \to A + B@f$): one input, both outputs, so it keeps
 *  totality, surjectivity and injectivity but not univalence. */
export constexpr bool closed_under(Law w, Node n) {
  switch (n) {
    case Node::Compose:
    case Node::Tensor:
      return true;
    case Node::Sum:
      return w != Law::Univalent;
    default:
      return false;
  }
}
/** @brief Variance in the inclusion order: total and surjective are
 *  @b up-sets (@c R @c ≤ @c S and @c R total ⇒ @c S total), univalent and
 *  injective @b down-sets (@c S univalent ⇒ @c R univalent). */
export constexpr bool is_up_set(Law w) {
  return w == Law::Total || w == Law::Surjective;
}
/** @brief The dagger's action: @c ° carries total to surjective and univalent
 *  to injective, an involution on the laws. */
export constexpr Law dagger(Law w) {
  switch (w) {
    case Law::Total:
      return Law::Surjective;
    case Law::Surjective:
      return Law::Total;
    case Law::Univalent:
      return Law::Injective;
    case Law::Injective:
      return Law::Univalent;
  }
  return w;
}

/** @brief The engine, one for every law and every representation: a node's
 *  answer in K₃ from the law's facts and its legs' answers @c a, @c b.  Where
 *  the set is closed under the node, both legs; a down-set holds @c f @c & @c g
 *  when it holds @c f or @c g (@c f @c & @c g @c ≤ @c f), an up-set holds
 *  @c f @c | @c g likewise; @c ° is answered by the operand at the dagger law
 *  (@c a, looked up by the caller); @c ~ by no fact.  @c True where inferred,
 *  @c Unknown where no fact applies, never @c False: the facts certify, they
 *  do not refute (sound, not complete).  So for a closed set @c S,
 *  @c S(f) @c ∧ @c S(g) @c ≤ @c S(f @c >> @c g): a law of the sets' χ, tested
 *  in @c rows_test. */
export constexpr dedekind::category::Ternary infer(
    Law w, Node n, dedekind::category::Ternary a,
    dedekind::category::Ternary b = dedekind::category::Ternary::Unknown) {
  using dedekind::category::Inf;
  using dedekind::category::Sup;
  using dedekind::category::Ternary;
  switch (n) {
    case Node::Compose:
    case Node::Tensor:
    case Node::Sum:
      return closed_under(w, n) ? Inf{}(a, b) : Ternary::Unknown;
    case Node::Meet:
      return is_up_set(w) ? Ternary::Unknown : Sup{}(a, b);
    case Node::Join:
      return is_up_set(w) ? Sup{}(a, b) : Ternary::Unknown;
    case Node::Not:
    case Node::Universe:
    case Node::Comprehension:
      return Ternary::Unknown;  // a leaf answers by its shape, not here
    case Node::Converse:
      return a;
  }
  return Ternary::Unknown;
}

/** @brief The laws an arrow is certified: one answer in K₃ per law, a
 *  profile (@c category::Profile) over the four.  A @c constexpr value, so
 *  the engine is read by the compiler on a typed relation (the traits of
 *  @c :cartesian, below) and by the program over a @c RelExpr
 *  (@c relational:rows, @c laws): one engine, two readers. */
export using Laws = dedekind::category::Profile<Law, 4>;
/** @brief The engine at one node and one law, as a function of the law; the
 *  converse reads its operand at the dagger law. */
struct NodeAt {
  Node n;
  Laws a, b;
  constexpr dedekind::category::Ternary operator()(Law w) const {
    return infer(w, n, n == Node::Converse ? a[dagger(w)] : a[w], b[w]);
  }
};
/** @brief Declared answers, read off four witnesses. */
export constexpr Laws laws_from(bool total, bool univalent, bool injective,
                                bool surjective) {
  Laws p;
  if (total) p = p.with(Law::Total);
  if (univalent) p = p.with(Law::Univalent);
  if (injective) p = p.with(Law::Injective);
  if (surjective) p = p.with(Law::Surjective);
  return p;
}
/** @brief The engine at a node, law by law: the legs' answers in, the
 *  node's out; @c ° reads its operand at the dagger law. */
export constexpr Laws node_laws(Node n, const Laws& a, const Laws& b = {}) {
  return Laws::tabulate(NodeAt{n, a, b});
}
namespace detail_laws_witness {
using dedekind::category::Ternary;
static_assert(infer(Law::Total, Node::Compose, Ternary::True, Ternary::True) ==
                  Ternary::True,
              "lt(f) ∧ lt(g) ⇒ lt(f >> g): closure under composition");
static_assert(infer(Law::Total, Node::Compose, Ternary::True,
                    Ternary::Unknown) == Ternary::Unknown,
              "… and nothing without both legs");
static_assert(infer(Law::Univalent, Node::Meet, Ternary::Unknown,
                    Ternary::True) == Ternary::True,
              "a down-set holds f & g as soon as it holds g");
static_assert(infer(Law::Total, Node::Meet, Ternary::True, Ternary::True) ==
                  Ternary::Unknown,
              "an up-set is certified nothing of a meet: sound, not complete");
static_assert(infer(Law::Univalent, Node::Sum, Ternary::True, Ternary::True) ==
                  Ternary::Unknown,
              "the sum of two tables has both their rows above the one input");
static_assert(dagger(dagger(Law::Injective)) == Law::Injective,
              "° is an involution on the laws");
static_assert(node_laws(Node::Converse,
                        node_laws(Node::Converse,
                                  laws_from(true, true, false, false))) ==
                  laws_from(true, true, false, false),
              "°° is the identity on an arrow's laws");
}  // namespace detail_laws_witness

/** @brief The engine read for a typed relation: its four laws as the
 *  @c :cartesian traits answer them, declared on a leaf or inferred on a node
 *  (the readers in the @c category namespace below). */
export template <typename R>
inline constexpr Laws laws_of_v =
    laws_from(dedekind::category::is_left_total_v<R>,
              dedekind::category::is_right_unique_v<R>,
              dedekind::category::is_left_unique_v<R>,
              dedekind::category::is_right_total_v<R>);

}  // namespace dedekind::relational

// ── Trait registry: relation-property certificates for :dyadic's predicates ──
// These are STRUCTURE-INDEPENDENT relation-algebra facts about the predicates
// defined in THIS partition (Δ = @c DiagPred, the relative product =
// @c ComposePred), so they live here: a client importing only
// @c dedekind.relational sees them, without pulling in @c order / @c algebra.
// The term grammar's graphs (@c π_2 @c == @c T) carry their certificates in
// @c order/halfspace + @c algebra/halfspace_transport.  Moved here in PR #797
// (Copilot review) so relation semantics are self-contained; a dropped
// certificate is invisible to a build, so each is witnessed below (compile
// error on regress).
namespace dedekind::category {

// LEAF: the diagonal Δ = {(a,a)} is a TOTAL FUNCTION (a ↦ a) --- single-valued
// (right-unique) AND entire (left-total).
template <typename A, typename L, typename C>
inline constexpr bool is_right_unique_v<
    dedekind::sets::Comprehension<dedekind::sets::𝔸<std::pair<A, A>, L, C>,
                                  dedekind::relational::DiagPred<A>>> = true;
template <typename A, typename L, typename C>
inline constexpr bool is_left_total_v<
    dedekind::sets::Comprehension<dedekind::sets::𝔸<std::pair<A, A>, L, C>,
                                  dedekind::relational::DiagPred<A>>> = true;

// LEAF: Δ is also injective and surjective: an isomorphism of Rel.
template <typename A, typename L, typename C>
inline constexpr bool is_left_unique_v<
    dedekind::sets::Comprehension<dedekind::sets::𝔸<std::pair<A, A>, L, C>,
                                  dedekind::relational::DiagPred<A>>> = true;
template <typename A, typename L, typename C>
inline constexpr bool is_right_total_v<
    dedekind::sets::Comprehension<dedekind::sets::𝔸<std::pair<A, A>, L, C>,
                                  dedekind::relational::DiagPred<A>>> = true;

// NODES: each trait reads the engine (relational::infer, through node_laws)
// on the operands' laws, as the run-time fold over a RelExpr does.  The
// relative product R;S (the retained intermediate @c B reconstructs the factor
// relations), the converse (the swapped predicate's carrier reconstructs its
// operand), the meet R ∧ S (RelAnd).
template <typename A, typename C, typename L, typename PR, typename PS,
          typename B, typename Card>
inline constexpr bool is_left_total_v<dedekind::sets::Comprehension<
    dedekind::sets::𝔸<std::pair<A, C>, L, Card>,
    dedekind::relational::ComposePred<PR, PS, B>>> =
    dedekind::relational::node_laws(
        dedekind::relational::Node::Compose,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<A, B>, L, Card>, PR>>,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<B, C>, L, Card>, PS>>)
        [dedekind::relational::Law::Total] == Ternary::True;
template <typename A, typename C, typename L, typename PR, typename PS,
          typename B, typename Card>
inline constexpr bool is_right_unique_v<dedekind::sets::Comprehension<
    dedekind::sets::𝔸<std::pair<A, C>, L, Card>,
    dedekind::relational::ComposePred<PR, PS, B>>> =
    dedekind::relational::node_laws(
        dedekind::relational::Node::Compose,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<A, B>, L, Card>, PR>>,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<B, C>, L, Card>, PS>>)
        [dedekind::relational::Law::Univalent] == Ternary::True;
template <typename A, typename C, typename L, typename PR, typename PS,
          typename B, typename Card>
inline constexpr bool is_left_unique_v<dedekind::sets::Comprehension<
    dedekind::sets::𝔸<std::pair<A, C>, L, Card>,
    dedekind::relational::ComposePred<PR, PS, B>>> =
    dedekind::relational::node_laws(
        dedekind::relational::Node::Compose,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<A, B>, L, Card>, PR>>,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<B, C>, L, Card>, PS>>)
        [dedekind::relational::Law::Injective] == Ternary::True;
template <typename A, typename C, typename L, typename PR, typename PS,
          typename B, typename Card>
inline constexpr bool is_right_total_v<dedekind::sets::Comprehension<
    dedekind::sets::𝔸<std::pair<A, C>, L, Card>,
    dedekind::relational::ComposePred<PR, PS, B>>> =
    dedekind::relational::node_laws(
        dedekind::relational::Node::Compose,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<A, B>, L, Card>, PR>>,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<B, C>, L, Card>, PS>>)
        [dedekind::relational::Law::Surjective] == Ternary::True;
template <typename B, typename A, typename L, typename Card, typename P>
inline constexpr bool is_left_total_v<
    dedekind::sets::Comprehension<dedekind::sets::𝔸<std::pair<B, A>, L, Card>,
                                  dedekind::relational::SwapPred<P>>> =
    dedekind::relational::node_laws(
        dedekind::relational::Node::Converse,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<A, B>, L, Card>, P>>)
        [dedekind::relational::Law::Total] == Ternary::True;
template <typename B, typename A, typename L, typename Card, typename P>
inline constexpr bool is_right_unique_v<
    dedekind::sets::Comprehension<dedekind::sets::𝔸<std::pair<B, A>, L, Card>,
                                  dedekind::relational::SwapPred<P>>> =
    dedekind::relational::node_laws(
        dedekind::relational::Node::Converse,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<A, B>, L, Card>, P>>)
        [dedekind::relational::Law::Univalent] == Ternary::True;
template <typename B, typename A, typename L, typename Card, typename P>
inline constexpr bool is_left_unique_v<
    dedekind::sets::Comprehension<dedekind::sets::𝔸<std::pair<B, A>, L, Card>,
                                  dedekind::relational::SwapPred<P>>> =
    dedekind::relational::node_laws(
        dedekind::relational::Node::Converse,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<A, B>, L, Card>, P>>)
        [dedekind::relational::Law::Injective] == Ternary::True;
template <typename B, typename A, typename L, typename Card, typename P>
inline constexpr bool is_right_total_v<
    dedekind::sets::Comprehension<dedekind::sets::𝔸<std::pair<B, A>, L, Card>,
                                  dedekind::relational::SwapPred<P>>> =
    dedekind::relational::node_laws(
        dedekind::relational::Node::Converse,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<A, B>, L, Card>, P>>)
        [dedekind::relational::Law::Surjective] == Ternary::True;
template <typename A, typename B, typename L, typename Card, typename PR,
          typename PS>
inline constexpr bool is_left_total_v<
    dedekind::sets::Comprehension<dedekind::sets::𝔸<std::pair<A, B>, L, Card>,
                                  dedekind::sets::RelAnd<PR, PS>>> =
    dedekind::relational::node_laws(
        dedekind::relational::Node::Meet,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<A, B>, L, Card>, PR>>,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<A, B>, L, Card>, PS>>)
        [dedekind::relational::Law::Total] == Ternary::True;
template <typename A, typename B, typename L, typename Card, typename PR,
          typename PS>
inline constexpr bool is_right_unique_v<
    dedekind::sets::Comprehension<dedekind::sets::𝔸<std::pair<A, B>, L, Card>,
                                  dedekind::sets::RelAnd<PR, PS>>> =
    dedekind::relational::node_laws(
        dedekind::relational::Node::Meet,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<A, B>, L, Card>, PR>>,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<A, B>, L, Card>, PS>>)
        [dedekind::relational::Law::Univalent] == Ternary::True;
template <typename A, typename B, typename L, typename Card, typename PR,
          typename PS>
inline constexpr bool is_left_unique_v<
    dedekind::sets::Comprehension<dedekind::sets::𝔸<std::pair<A, B>, L, Card>,
                                  dedekind::sets::RelAnd<PR, PS>>> =
    dedekind::relational::node_laws(
        dedekind::relational::Node::Meet,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<A, B>, L, Card>, PR>>,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<A, B>, L, Card>, PS>>)
        [dedekind::relational::Law::Injective] == Ternary::True;
template <typename A, typename B, typename L, typename Card, typename PR,
          typename PS>
inline constexpr bool is_right_total_v<
    dedekind::sets::Comprehension<dedekind::sets::𝔸<std::pair<A, B>, L, Card>,
                                  dedekind::sets::RelAnd<PR, PS>>> =
    dedekind::relational::node_laws(
        dedekind::relational::Node::Meet,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<A, B>, L, Card>, PR>>,
        dedekind::relational::laws_of_v<dedekind::sets::Comprehension<
            dedekind::sets::𝔸<std::pair<A, B>, L, Card>, PS>>)
        [dedekind::relational::Law::Surjective] == Ternary::True;

static_assert(
    is_left_unique_v<decltype(dedekind::relational::diag<bool>())> &&
        is_right_total_v<decltype(dedekind::relational::diag<bool>())>,
    "Δ is an isomorphism of Rel: all four laws");
static_assert(is_left_total_v<decltype(dedekind::relational::converse(
                      dedekind::relational::diag<bool>()))> &&
                  is_right_unique_v<decltype(dedekind::relational::converse(
                      dedekind::relational::diag<bool>()))>,
              "Δ° is a map: the dagger carries Δ's laws");
static_assert(
    dedekind::relational::laws_of_v<
        decltype(dedekind::relational::diag<bool>() >>
                 dedekind::relational::converse(
                     dedekind::relational::diag<bool>()))> ==
        dedekind::relational::laws_from(true, true, true, true),
    "Δ ; Δ° is an isomorphism: the four sets are closed under composition");
static_assert(
    is_right_unique_v<decltype(dedekind::relational::diag<bool>() &
                               dedekind::relational::diag<bool>())> &&
        is_left_unique_v<decltype(dedekind::relational::diag<bool>() &
                                  dedekind::relational::diag<bool>())> &&
        !is_left_total_v<decltype(dedekind::relational::diag<bool>() &
                                  dedekind::relational::diag<bool>())>,
    "Δ ∧ Δ: the down-sets hold a meet, the up-sets are certified nothing of it "
    "though Δ ∧ Δ = Δ is total: sound, not complete");

static_assert(is_right_unique_v<decltype(dedekind::relational::diag<bool>())>,
              "Δ is FUNCTIONAL (single-valued).");
static_assert(is_left_total_v<decltype(dedekind::relational::diag<bool>())>,
              "Δ is ENTIRE (total): a ↦ a for every a.");
static_assert(is_right_unique_v<decltype(dedekind::relational::diag<bool>() >>
                                         dedekind::relational::diag<bool>())>,
              "Δ;Δ is FUNCTIONAL: the NODE rule composes through >>.");
static_assert(is_left_total_v<decltype(dedekind::relational::diag<bool>() >>
                                       dedekind::relational::diag<bool>())>,
              "Δ;Δ is ENTIRE: the NODE rule composes through >>.");

// ── The laws of an endo-relation, derived through the operations (#1047) ─────
// The <T, Rel> laws (:mereology, :equivalence) on a relation over A × A.  Two
// leaves declare: Δ is equality (so reflexive, symmetric, transitive and
// antisymmetric follow in :equivalence), and relation_of(op) has every law op
// has on A.  Every node derives its laws from its legs by a rule that holds
// for all relations; where a law is not preserved in general (transitivity
// through ∪ or ;, connexity through ∩) no rule is stated, so a composite that
// happens to have it is not certified: sound, not complete.
namespace detail_endo_laws {
template <typename A, typename L, typename C, typename P>
using Endo =
    dedekind::sets::Comprehension<dedekind::sets::𝔸<std::pair<A, A>, L, C>, P>;
}  // namespace detail_endo_laws
using dedekind::relational::ComposePred;
using dedekind::relational::DiagPred;
using dedekind::relational::PairwisePred;
using dedekind::relational::SwapPred;
using dedekind::sets::RelAnd;
using dedekind::sets::RelOr;
using detail_endo_laws::Endo;

// LEAF Δ: equality, where the carrier's == is (DiagPred compares by ==, so
// over double (NaN, NaN) is no member and Δ no equality: the carrier's
// certificate, not a new one).
template <typename A, typename L, typename C>
struct is_equality<A, Endo<A, L, C, DiagPred<A>>>
    : std::bool_constant<is_equality_v<A, std::equal_to<A>>> {};
// LEAF relation_of(op): the laws of op on A, as op's.
template <typename A, typename L, typename C, typename Op>
struct is_equality<A, Endo<A, L, C, PairwisePred<Op>>>
    : std::bool_constant<is_equality_v<A, Op>> {};
template <typename A, typename L, typename C, typename Op>
inline constexpr bool is_reflexive_v<A, Endo<A, L, C, PairwisePred<Op>>> =
    is_reflexive_v<A, Op>;
template <typename A, typename L, typename C, typename Op>
inline constexpr bool is_symmetric_v<A, Endo<A, L, C, PairwisePred<Op>>> =
    is_symmetric_v<A, Op>;
template <typename A, typename L, typename C, typename Op>
inline constexpr bool is_transitive_v<A, Endo<A, L, C, PairwisePred<Op>>> =
    is_transitive_v<A, Op>;
template <typename A, typename L, typename C, typename Op>
inline constexpr bool is_antisymmetric_v<A, Endo<A, L, C, PairwisePred<Op>>> =
    is_antisymmetric_v<A, Op>;
template <typename A, typename L, typename C, typename Op>
inline constexpr bool is_connex_v<A, Endo<A, L, C, PairwisePred<Op>>> =
    is_connex_v<A, Op>;

// NODE R ∩ S: reflexive, symmetric, transitive when both legs are
// ((R∩S);(R∩S) ≤ R;R ∩ S;S); antisymmetric when either is.
template <typename A, typename L, typename C, typename PR, typename PS>
inline constexpr bool is_reflexive_v<A, Endo<A, L, C, RelAnd<PR, PS>>> =
    is_reflexive_v<A, Endo<A, L, C, PR>> &&
    is_reflexive_v<A, Endo<A, L, C, PS>>;
template <typename A, typename L, typename C, typename PR, typename PS>
inline constexpr bool is_symmetric_v<A, Endo<A, L, C, RelAnd<PR, PS>>> =
    is_symmetric_v<A, Endo<A, L, C, PR>> &&
    is_symmetric_v<A, Endo<A, L, C, PS>>;
template <typename A, typename L, typename C, typename PR, typename PS>
inline constexpr bool is_transitive_v<A, Endo<A, L, C, RelAnd<PR, PS>>> =
    is_transitive_v<A, Endo<A, L, C, PR>> &&
    is_transitive_v<A, Endo<A, L, C, PS>>;
template <typename A, typename L, typename C, typename PR, typename PS>
inline constexpr bool is_antisymmetric_v<A, Endo<A, L, C, RelAnd<PR, PS>>> =
    is_antisymmetric_v<A, Endo<A, L, C, PR>> ||
    is_antisymmetric_v<A, Endo<A, L, C, PS>>;

// NODE R ∪ S: reflexive and connex when either leg is; symmetric when both.
template <typename A, typename L, typename C, typename PR, typename PS>
inline constexpr bool is_reflexive_v<A, Endo<A, L, C, RelOr<PR, PS>>> =
    is_reflexive_v<A, Endo<A, L, C, PR>> ||
    is_reflexive_v<A, Endo<A, L, C, PS>>;
template <typename A, typename L, typename C, typename PR, typename PS>
inline constexpr bool is_symmetric_v<A, Endo<A, L, C, RelOr<PR, PS>>> =
    is_symmetric_v<A, Endo<A, L, C, PR>> &&
    is_symmetric_v<A, Endo<A, L, C, PS>>;
template <typename A, typename L, typename C, typename PR, typename PS>
inline constexpr bool is_connex_v<A, Endo<A, L, C, RelOr<PR, PS>>> =
    is_connex_v<A, Endo<A, L, C, PR>> || is_connex_v<A, Endo<A, L, C, PS>>;

// NODE R°: every law of an endo-relation survives the converse (each is
// invariant under swapping the two columns).
template <typename A, typename L, typename C, typename P>
inline constexpr bool is_reflexive_v<A, Endo<A, L, C, SwapPred<P>>> =
    is_reflexive_v<A, Endo<A, L, C, P>>;
template <typename A, typename L, typename C, typename P>
inline constexpr bool is_symmetric_v<A, Endo<A, L, C, SwapPred<P>>> =
    is_symmetric_v<A, Endo<A, L, C, P>>;
template <typename A, typename L, typename C, typename P>
inline constexpr bool is_transitive_v<A, Endo<A, L, C, SwapPred<P>>> =
    is_transitive_v<A, Endo<A, L, C, P>>;
template <typename A, typename L, typename C, typename P>
inline constexpr bool is_antisymmetric_v<A, Endo<A, L, C, SwapPred<P>>> =
    is_antisymmetric_v<A, Endo<A, L, C, P>>;
template <typename A, typename L, typename C, typename P>
inline constexpr bool is_connex_v<A, Endo<A, L, C, SwapPred<P>>> =
    is_connex_v<A, Endo<A, L, C, P>>;

// NODE R;S (endo): reflexive when both legs are (Δ = Δ;Δ ≤ R;S).  Transitivity
// is not preserved by composition (two equivalences compose to an equivalence
// only when they commute), so no rule.
template <typename A, typename L, typename C, typename PR, typename PS>
inline constexpr bool is_reflexive_v<A, Endo<A, L, C, ComposePred<PR, PS, A>>> =
    is_reflexive_v<A, Endo<A, L, C, PR>> &&
    is_reflexive_v<A, Endo<A, L, C, PS>>;

// Witnesses: the type-level reading on the composites.  The value-level
// reading (the laws at points, exhaustive over 𝔹) is in structure_test.
static_assert(
    IsEquality<bool, decltype(dedekind::relational::diag<bool>())> &&
        IsEquivalence<bool, decltype(dedekind::relational::diag<bool>())> &&
        IsAntisymmetric<bool, decltype(dedekind::relational::diag<bool>())>,
    "Δ is equality; its equivalence laws and antisymmetry follow");
static_assert(
    IsTotalOrder<bool, decltype(dedekind::relational::relation_of<bool>(
                           std::less_equal<bool>{}))>,
    "≤ on 𝔹 as a set of pairs inherits the chain laws of "
    "std::less_equal<bool>");
static_assert(
    IsReflexive<bool, decltype(dedekind::relational::relation_of<bool>(
                                   std::less_equal<bool>{}) &
                               dedekind::relational::converse(
                                   dedekind::relational::relation_of<bool>(
                                       std::less_equal<bool>{})))> &&
        IsAntisymmetric<bool,
                        decltype(dedekind::relational::relation_of<bool>(
                                     std::less_equal<bool>{}) &
                                 dedekind::relational::converse(
                                     dedekind::relational::relation_of<bool>(
                                         std::less_equal<bool>{})))>,
    "≤ ∩ ≥ is reflexive and antisymmetric by the meet rules");
static_assert(IsReflexive<bool, decltype(dedekind::relational::diag<bool>() >>
                                         dedekind::relational::diag<bool>())>,
              "Δ;Δ is reflexive by the composition rule");
static_assert(
    !IsEquality<double, decltype(dedekind::relational::diag<double>())> &&
        !IsReflexive<double, decltype(dedekind::relational::diag<double>())>,
    "Δ over double is no equality: (NaN, NaN) is no member");
// A compile-time value in our own language, checked both ways: ≥ on K₃ as a
// set of pairs.  The concept holds on its type (the leaf reads ≥'s certificate,
// which the law decides), and the law holds on the value itself, called
// through the set's binary call.
static_assert(
    IsReflexive<
        Ternary,
        std::remove_cvref_t<decltype(dedekind::relational::relation_of<Ternary>(
            std::greater_equal<Ternary>{}))>> &&
        reflexive_on(dedekind::relational::relation_of<Ternary>(
                         std::greater_equal<Ternary>{}),
                     Ternary::False, Ternary::True),
    "≥ on K₃ as a set of pairs: reflexive by the concept and by the law");
static_assert(
    IsBinaryFunction<decltype(dedekind::relational::diag<bool, Kleene>()), bool,
                     bool, Ternary>,
    "Δ answering in K₃ is a function, read with its own truth object");
static_assert(
    IsBinaryRelation<
        std::remove_cvref_t<decltype(~dedekind::relational::diag<bool>())>,
        bool, bool> &&
        (~dedekind::relational::diag<bool>())(false, true) &&
        !(~dedekind::relational::diag<bool>())(true, true),
    "the complement keeps the binary call: the lattice nodes forward their "
    "arguments, whatever their number");
}  // namespace dedekind::category
