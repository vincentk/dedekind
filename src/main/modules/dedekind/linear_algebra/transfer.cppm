/**
 * @file dedekind/linear_algebra/transfer.cppm
 * @partition :transfer
 * @brief Semiring-generic low-rank transfer operators: the bra·ket inner
 *        product, the @c ⊕/⊗ matrix-product kernel, and the rank-1 collapse
 *        @c D² @c = @c λ@c ·@c D that makes a transfer @b power analytic.
 *
 * @copyright 2026 The Dedekind Authors
 * Licensed under the Apache License, Version 2.0.
 *
 * @section transfer__Motivation
 * The dense @c :mat2x2 and the intensional @c :diagonal carriers multiply
 * entries with the built-in ring @c · — so a max-plus dioid, which has no
 * C++ @c operator*, cannot be an entry type.  This partition supplies the
 * missing @b semiring surface, routing every scalar product through an
 * @c Mult @c = @c ⊗ functor and every scalar sum through @c Add @c = @c ⊕,
 * defaulted (like @ref dedekind::optimization::semiring_closure) from
 * @c dedekind::algebra::semiring_ops<S>.  The one gate is
 * @c dedekind::category::IsSemiring — never @c HasRingOperators.
 *
 * @section transfer__The_Rank_1_Collapse
 * A rank-1 dyad @c M @c = @c |v⟩⟨w| (an @ref OuterProduct with a semiring
 * @c Mult) composes with itself in closed form:
 * @f[
 *   (M \cdot M)(i,j) \;=\; \bigoplus_k v_i \otimes w_k \otimes v_k \otimes w_j
 *     \;=\; v_i \otimes \Big(\underbrace{\bigoplus_k w_k \otimes v_k}_{\lambda
 *     \,=\, \langle w | v \rangle}\Big) \otimes w_j
 * \;\stackrel{\text{comm.}}{=}\;
 * \lambda \otimes M(i,j).
 * @f]
 * The last step (moving @c λ left past @c v_i) needs a @b commutative @c ⊗, so
 * @c λ is central; the tropical carriers (max-plus / min-plus) are commutative.
 * Over a @b noncommutative semiring the middle scalar stays put
 * (@c M²(i,j) @c = @c v_i @c ⊗ @c λ @c ⊗ @c w_j) and does not collapse.
 * So (for commutative @c ⊗) @c M^n @c = @c λ^{n-1}@c M and the transfer power
 * never iterates: the
 * @b whole memo is the one scalar @c λ.  This is @c rank @c = @c 1 of the
 * Fliess / Carlyle–Paz law @c rank(Hankel) @c = @c dim(minimal @c memo).  For
 * a max-plus carrier @c λ @c = @c ⟨w|v⟩ @c = @c max_k(w_k @c + @c v_k) is the
 * tropical eigenvalue; the choice of semiring is the choice of problem
 * (@c bool @c ⟹ reachability, @c MaxPlus @c ⟹ critical path).
 *
 * @note "Alles Gescheite ist schon gedacht worden, man muß nur versuchen, es
 *        noch einmal zu denken." — J. W. von Goethe.  Here: the transfer
 *        matrix of statistical mechanics, met again as a rank-1 dyad.
 *
 * @see <a href="https://github.com/vincentk/dedekind/issues/319">#319
 *     undergraduate graph theory</a> (work in progress): shortest paths and
 *     reachability as the closure @c star, named as such, and components.
 * @see <a href="https://github.com/vincentk/dedekind/issues/297">#297
 *     undergraduate linear algebra</a> (work in progress): general eigen
 *     theory beyond the rank-one eigenvalue.
 */
module;

#include <array>
#include <concepts>
#include <cstddef>
#include <functional>
#include <type_traits>
#include <utility>

export module dedekind.linear_algebra:transfer;

import dedekind.algebra;    // IsSemiring, semiring_ops, Tropical/MaxPlus, ⊕/⊗
import dedekind.category;   // IsArrow, IsSemiring, unit_v, closure, Boole
import dedekind.order;      // IsDirectedSet
import dedekind.relational; // converse / is_relation (Tarski :dyadic, #792)
import dedekind.sets; // dedekind::sets::Comprehension<dedekind::sets::𝔸<pair,L>, P> — the DSL relation carrier
import :diagonal;     // OuterProduct — the rank-1 dyad carrier
import :matnxn;       // Mat(S) = MatNxNV<S,N>: the certified matrix semiring

namespace dedekind::linear_algebra {

/**
 * @brief The one reduction the transfer surface keeps: a structured @c ⊕-fold
 *        @c ⊕_{k<N} @c term(k) over the (low, fixed) rank index, the empty fold
 *        being the @c ⊕-identity.  A fold-expression, not an imperative loop —
 *        the DSL folds @b structurally, so the reduction stays intensional
 *        until an optimum "means it".
 *
 * @tparam Add  The @c ⊕ functor.
 * @param  zero The @c ⊕-identity (0-bar), the value of the empty (@c N=0) fold.
 * @param  term The intensional summand @c k @c ↦ @c term(k).
 */
template <typename Add, typename S, typename Term, std::size_t... K>
constexpr S add_fold(std::index_sequence<K...>, S zero, Term term) {
  S acc = zero;
  ((acc = Add{}(acc, term(K))), ...);  // structured ⊕-fold over the rank pack
  return acc;
}

/**
 * @brief The bra·ket inner product @c ⟨w|v⟩ @c = @c ⊕_{k<N} @c w(k) @c ⊗
 *        @c v(k) over a semiring.  Bra @c w and ket @c v are @c IsArrow
 *        factors (index → scalar); @c N is the shared dimension.
 *
 * @details For a tropical carrier this is @c max_k(w_k @c + @c v_k) — the
 *          max-plus eigenvalue that governs the rank-1 transfer power.  The
 *          @c ⊕-fold over the (low) rank dimension is the matrix-contraction
 *          kernel, evaluated as a bounded compile-time reduction.
 *
 * @note This folds an @b enumerated finite index @f$k<N@f$.  The general
 *       ambition is a structure-directed @f$\Sigma@f$ that @b collapses the sum
 *       instead of enumerating it --- the first concrete case being
 *       @c geometric_sum below, the finite geometric / cyclic closed form (from
 *       which the DFT --- @b Discrete @b Fourier @b Transform --- / character
 *       orthogonality falls out with no walk of the index).  A truly
 *       @b intensional @f$\Sigma_d@f$ over an infinite domain
 *       is the tracked follow-up; both share this @b reduction role, differing
 *       in strategy.
 */
export template <
    std::size_t N, typename Bra, typename Ket,
    typename S = typename std::remove_cvref_t<Bra>::Codomain,
    typename Add = typename dedekind::algebra::semiring_ops<S>::add,
    typename Mult = typename dedekind::algebra::semiring_ops<S>::mult>
  requires dedekind::category::IsArrow<Bra> &&
           dedekind::category::IsArrow<Ket> &&
           dedekind::category::IsSemiring<S, Add, Mult>
constexpr S inner_product(const Bra& w, const Ket& v) {
  using WD = typename std::remove_cvref_t<Bra>::Domain;
  using VD = typename std::remove_cvref_t<Ket>::Domain;
  return add_fold<Add>(std::make_index_sequence<N>{},
                       dedekind::category::unit<S>(Add{}), [&](std::size_t k) {
                         return Mult{}(w(static_cast<WD>(k)),
                                       v(static_cast<VD>(k)));
                       });
}

// ---------------------------------------------------------------------------
// The structure-directed Σ: geometric_sum collapses Σ_{k<N} r^k in O(log N) by
// DOUBLING — S(2m) = S(m) ⊕ rᵐ ⊗ S(m) — using only the semiring ⊕/⊗.  So it is
// DIVISION-FREE and correct over ANY rig (tropical, bool, ℤ/2^w, and a field
// alike), never an O(N) walk of the index, and free of the overflow-prone
// unconditional final square a plain fast-power would incur.  Over a FIELD, for
// a PRIMITIVE N-th root of unity ζ and ANY exponent m, the ratio r = ζ^m gives
// the DFT / character orthogonality Σ_{k∈ℤ/N} ζ^{mk} = N·[N|m]: N·1 when N|m
// (r=1), else exactly 0.  The doubling realises the cancellation --- at the top
// factor (1 ⊕ ζ^{N/2}) = (1 ⊕ (−1)) = 0 ONLY in the even-N, coprime-m case
// (ζ^{N/2}=−1 needs N even); for odd N or a non-primitive r = ζ^m (smaller
// order, e.g. ζ₈² = i with i⁴ = 1 ≠ −1) the sum still vanishes, with the
// cancellation occurring LOWER in the recursion instead.  That
// orthogonality is FIELD-specific — it needs the additive inverse −1; the
// ALGORITHM stays semiring-generic, but over a bare rig with only r^N = 1 the
// sum need not vanish (e.g. r = 3 in ℤ/8: 3²=1 yet 1+3 = 4).
// This is the FIRST concrete structured reduction — the finite geometric case;
// the
// general intensional Σ_d over an infinite function-space domain (the L² inner
// product) is a tracked follow-up that adds a domain/reduction abstraction on
// top of this closed form.
// ---------------------------------------------------------------------------

namespace detail_geom {
/** @brief @f$(\sum_{k<N} r^k,\ r^N)@f$ by @c O(log @c N) doubling,
 *  @b division-free (only the semiring @c ⊕/@c ⊗), so correct over any rig and
 *  free of an overflow-prone unconditional final square.
 *  @c S(2m)=S(m)⊕rᵐ⊗S(m); the odd step adds the trailing term and advances the
 *  running power. */
template <typename S, typename Add, typename Mult>
constexpr std::pair<S, S> geo_pair(const S& r, std::size_t N) {
  const S zero = dedekind::category::unit<S>(Add{});
  const S one = dedekind::category::unit<S>(Mult{});
  if (N == 0) return {zero, one};
  const std::pair<S, S> lo =
      geo_pair<S, Add, Mult>(r, N / 2);                  // Σ_{k<⌊N/2⌋}, r^⌊N/2⌋
  S sum = Add{}(lo.first, Mult{}(lo.second, lo.first));  // Σ_{k<2⌊N/2⌋}
  S pow = Mult{}(lo.second, lo.second);                  // r^{2⌊N/2⌋}
  if (N & 1u) {  // odd: + r^{N-1}, then r^N
    sum = Add{}(sum, pow);
    pow = Mult{}(pow, r);
  }
  return {sum, pow};
}
}  // namespace detail_geom

/**
 * @brief The @b structure-directed finite geometric sum
 *        @f$\sum_{k=0}^{N-1} r^k@f$, in closed form.
 *
 * @details The closed-form sibling of @c inner_product's @c add_fold: it
 *          collapses the geometric sum by @b doubling in @c O(log @c N) rather
 *          than walking the @c N terms, using @b only the semiring @c ⊕/@c ⊗
 *          --- @b division-free, hence correct over @b any rig (tropical,
 *          @c bool, @c ℤ/2^w, and a field alike; no truncating-division or
 *          modular-cancellation hazard).  Over a @b field, for a @b primitive
 *          @c N-th root of unity @f$\zeta@f$ and @b any exponent @c m, the
 * ratio
 *          @f$r=\zeta^m@f$ gives the @b DFT / character orthogonality
 *          @f$\sum_{k\in\mathbb{Z}/N}\zeta^{\,mk} = N\,[\,N \mid m\,]@f$ ---
 *          @f$N\cdot 1@f$ when @f$N\mid m@f$ (@f$r=1@f$), else @b exactly
 *          @f$0@f$ --- decided without touching a single grid point.  The
 *          doubling realises it: the top factor @f$1\oplus\zeta^{N/2}=0@f$ ONLY
 *          in the @b even-@c N, coprime-@c m case (@f$\zeta^{N/2}=-1@f$ needs
 *          @c N even); for odd @c N or a non-primitive @f$r=\zeta^m@f$ (smaller
 *          order, e.g. @f$\zeta_8^2=i@f$ with @f$i^4=1\neq -1@f$) the sum still
 *          vanishes, the cancellation occurring @b lower in the recursion. That
 *          vanishing is @b field-specific (it needs the additive inverse
 *          @f$-1@f$): the sum is semiring-generic but need @b not vanish over a
 *          bare rig where merely @f$r^N=1@f$ (e.g. @f$r=3@f$ in @c ℤ/8, where
 *          @f$3^2=1@f$ yet the sum is @f$1+3=4\neq 0@f$).
 *
 *          Scope: this is the @b first concrete structured reduction --- the
 *          @b finite geometric / cyclic case (@c N is a finite @c size_t, @c r
 *          a single ratio).  The general @b intensional @f$\Sigma_d@f$ over an
 *          infinite function-space domain (the @c L² inner product) adds a
 *          domain / reduction abstraction on top of this and is the tracked
 *          follow-up; @c geometric_sum itself does @b not yet represent it.
 */
export template <
    typename S, typename Add = typename dedekind::algebra::semiring_ops<S>::add,
    typename Mult = typename dedekind::algebra::semiring_ops<S>::mult>
  requires dedekind::category::IsSemiring<S, Add, Mult>
constexpr S geometric_sum(const S& r, std::size_t N) {
  return detail_geom::geo_pair<S, Add, Mult>(r, N).first;
}

// ---------------------------------------------------------------------------
// The INTENSIONAL semimodule operations on the function space @c Sᴰ = { arrows
// @c D → @c S }: the pointwise @c ⊕ and the scalar @c ⊗-action, rule-backed.
// These are the intensional siblings of @c SemimoduleVec's EXTENSIONAL (array)
// @c ⊕ / @c ⊗ (@c :matnxn), reading the same @c ⊕/⊗ off @c semiring_ops<S>.
// Gated on @c IsArrow + @c IsSemiring, so they stay @b constexpr and
// @b std::function-free — the rule-type function-space surface (#537/#764)
// built on @c IsArrow, never on the erased carrier.  Semiring-GENERIC: the same
// combinators serve tropical CPM (max-plus), Boolean reachability, and the ℂ
// Fourier/DFT basis — the vector-side companions of @ref geometric_sum 's
// closed-form closure and @ref inner_product 's contraction.
// ---------------------------------------------------------------------------

/** @brief The scalar @c ⊗-action on an arrow @c f : D → S:
 *  @f$(c \odot f)(x) = c \otimes f(x)@f$.  An @c IsArrow (the scaled vector),
 *  carrying the scalar @c c and the arrow @c f. */
export template <typename F,
                 typename Mult = typename dedekind::algebra::semiring_ops<
                     typename std::remove_cvref_t<F>::Codomain>::mult>
struct Scaled {
  using Domain = typename std::remove_cvref_t<F>::Domain;
  using Codomain = typename std::remove_cvref_t<F>::Codomain;
  Codomain c;
  F f;
  constexpr Codomain operator()(const Domain& x) const {
    return Mult{}(c, f(x));
  }
};

/** @brief The pointwise @c ⊕ of two arrows over a shared domain:
 *  @f$(f \boxplus g)(x) = f(x) \oplus g(x)@f$.  An @c IsArrow (the sum vector).
 */
export template <typename F, typename G,
                 typename Add = typename dedekind::algebra::semiring_ops<
                     typename std::remove_cvref_t<F>::Codomain>::add>
struct PointwiseSum {
  using Domain = typename std::remove_cvref_t<F>::Domain;
  using Codomain = typename std::remove_cvref_t<F>::Codomain;
  F f;
  G g;
  constexpr Codomain operator()(const Domain& x) const {
    return Add{}(f(x), g(x));
  }
};

/** @brief Scale an arrow by a scalar --- the @f$c \odot f@f$ semimodule action.
 *  @see Scaled */
export template <
    typename F, typename S = typename std::remove_cvref_t<F>::Codomain,
    typename Add = typename dedekind::algebra::semiring_ops<S>::add,
    typename Mult = typename dedekind::algebra::semiring_ops<S>::mult>
  requires dedekind::category::IsArrow<F> &&
           // The scalar must be the arrow's OWN codomain semiring: a semimodule
           // scales values by their own ring.  Without this, S is deduced from
           // the scalar and can pick a DIFFERENT semiring (e.g. a bool scalar
           // on an unsigned-valued arrow selects semiring_ops<bool>, applying ∧
           // to the values while still advertising Codomain = unsigned).
           std::same_as<std::remove_cvref_t<S>,
                        typename std::remove_cvref_t<F>::Codomain> &&
           // (const-invocability of the stored arrow is now guaranteed by
           // IsArrow itself, #822 — Scaled::operator() const can always call
           // it.)
           dedekind::category::IsSemiring<S, Add, Mult>
constexpr Scaled<std::remove_cvref_t<F>, Mult> scaled(S c, F f) {
  return Scaled<std::remove_cvref_t<F>, Mult>{std::move(c), std::move(f)};
}

/** @brief Add two arrows pointwise --- the @f$f \boxplus g@f$ semimodule
 *  addition.  Both factors must share @c Domain and @c Codomain.
 *  @see PointwiseSum */
export template <
    typename F, typename G,
    typename S = typename std::remove_cvref_t<F>::Codomain,
    typename Add = typename dedekind::algebra::semiring_ops<S>::add,
    typename Mult = typename dedekind::algebra::semiring_ops<S>::mult>
  requires dedekind::category::IsArrow<F> && dedekind::category::IsArrow<G> &&
           std::same_as<typename std::remove_cvref_t<F>::Domain,
                        typename std::remove_cvref_t<G>::Domain> &&
           std::same_as<S, typename std::remove_cvref_t<G>::Codomain> &&
           // (both arrows' const-invocability is now guaranteed by IsArrow,
           // #822 — PointwiseSum::operator() const can always call them.)
           dedekind::category::IsSemiring<S, Add, Mult>
constexpr PointwiseSum<std::remove_cvref_t<F>, std::remove_cvref_t<G>, Add>
pointwise_sum(F f, G g) {
  return PointwiseSum<std::remove_cvref_t<F>, std::remove_cvref_t<G>, Add>{
      std::move(f), std::move(g)};
}

/** @brief Reflect an arrow through the origin of its domain: @f$(U f)(x) =
 *  f(-x)@f$ --- the parity operator @c U precomposed onto @c f.  The third
 *  intensional combinator (beside @ref Scaled / @ref PointwiseSum) that
 *  completes the surface: with them it ASSEMBLES the even projector
 *  @f$P = \tfrac12(I+U)@f$ as @c scaled(½, @c pointwise_sum(f, @c
 * reflected(f))), rather than hand-rolling pointwise @c + and scalar @c ·.
 * Requires the domain to carry unary negation (found by ADL on the domain
 * type).
 *
 *  @note COLLINEAR with @c dedekind::algebra 's halfspace-transport reflection
 *  (@c algebra/halfspace_transport.cppm: @c image / @c preimage of @c x↦c·x,
 * the
 *  @c c=−1 NEGATE branch, @f$\{x⋈P\}↦\{x⋈c·P\}@f$ with the sense flipped): the
 *  @b same sign point-map @c x↦−x, pulled back CONTRAVARIANTLY.  There it lands
 *  a @b typed @c Halfspace (the collapse-visible closed form, #816's
 *  "typed result only where it adds structure"); here it lands a @b general
 *  arrow --- the function-space face of one affine/sign transport (translate
 *  @c +K, scale/reflect @c c·) over distinct carriers (predicate / arrow /
 *  dense @c LinearMap).  @c preimage(f,S)=χ_S∘f is the predicate-side
 *  "precompose with a point-map"; this is the arrow-side.  Consolidating the
 *  point-map family across carriers is tracked as a follow-up. */
export template <typename F>
struct Reflected {
  F f;
  using Domain = typename std::remove_cvref_t<F>::Domain;
  using Codomain = typename std::remove_cvref_t<F>::Codomain;
  constexpr Codomain operator()(const Domain& x) const { return f(-x); }
};

/** @brief Reflect an arrow through its domain origin --- the parity @c U.
 *  @see Reflected */
export template <typename F>
  requires dedekind::category::IsArrow<F> &&
           // Check the EXACT call Reflected::operator() performs: f(-x).
           // IsArrow only proves f on a Domain value, but unary negation may
           // return a proxy or unrelated type, so f(-x) is not implied by
           // IsArrow<F> — verify it (and that -x is well-formed) here rather
           // than deferring to the wrapper body.
           requires(const std::remove_cvref_t<F>& cf,
                    const typename std::remove_cvref_t<F>::Domain& x) {
             cf(-x);
           }
constexpr Reflected<std::remove_cvref_t<F>> reflected(F f) {
  return Reflected<std::remove_cvref_t<F>>{std::move(f)};
}

/**
 * @brief The semiring matrix-product entry @c (A@c ⊗@c B)(i,j) @c = @c
 *        @c ⊕_{k<N} @c A(i,k) @c ⊗ @c B(k,j).  @c A and @c B are any
 *        @c (i,j)@c →@c S entry maps (e.g. an @ref OuterProduct); @c N is
 *        the contracted (middle) dimension.
 *
 * @details This is the @c ⊕/⊗ kernel the ring-wired @c :mat2x2 lacked.  It
 *          is rank-agnostic; the @ref inner_product above is its 1×1 face.
 */
export template <
    std::size_t N, typename A, typename B,
    typename S =
        std::remove_cvref_t<std::invoke_result_t<A, std::size_t, std::size_t>>,
    typename Add = typename dedekind::algebra::semiring_ops<S>::add,
    typename Mult = typename dedekind::algebra::semiring_ops<S>::mult>
  requires dedekind::category::IsSemiring<S, Add, Mult>
constexpr S matmul_entry(const A& a, const B& b, std::size_t i, std::size_t j) {
  return add_fold<Add>(std::make_index_sequence<N>{},
                       dedekind::category::unit<S>(Add{}),
                       [&](std::size_t k) { return Mult{}(a(i, k), b(k, j)); });
}

/**
 * @brief The rank-1 eigenvalue of a dyad @c M @c = @c |v⟩⟨w|: @c λ @c =
 *        @c ⟨w|v⟩.  Over a @b commutative semiring @c M² @c = @c λ@c ·@c M ---
 *        @c λ is central, so it factors out of @c M²(i,j) @c = @c v_i @c ⊗
 *        @c λ @c ⊗ @c w_j; the tropical carriers (max-plus / min-plus) are
 *        commutative.  Over a @b noncommutative semiring the middle scalar
 *        @b stays put (@c v_i @c ⊗ @c λ @c ⊗ @c w_j) and does @b not collapse
 * to
 *        @c λ@c ·@c M.  Reads the dyad's factors straight off the
 *        @ref OuterProduct.
 */
export template <std::size_t N, typename U, typename V, typename Mult>
constexpr auto eigenvalue(const OuterProduct<U, V, Mult>& m) {
  // ⟨w|v⟩ contracts the RIGHT factor (bra w = m.v) against the LEFT factor
  // (ket v = m.u) over the shared middle dimension --- using the @b same
  // @c Mult the dyad was built with, not the scalar's default ⊗, so the dyad's
  // entries and its eigenvalue are computed with one and the same operation.
  using S = typename std::remove_cvref_t<V>::Codomain;
  using Add = typename dedekind::algebra::semiring_ops<S>::add;
  return inner_product<N, V, U, S, Add, Mult>(m.v, m.u);
}

/**
 * @brief The closure of a length-@c L chain of transfers: the @c ⊗-fold of
 *        their per-bead eigenvalues @c ⊗_{m<L} @c bead(m).  A structured fold
 *        whose accumulator is a @b single scalar — because each transfer is
 *        rank-1, that scalar is the @b entire memo (@c dim @c = @c rank @c =
 *        @c 1).  Intensional: @c bead is an @c index→λ map, and nothing
 *        materialises until the value is forced ("realize it when you mean
 * it").
 */
export template <
    std::size_t L, typename Bead,
    typename S = std::remove_cvref_t<std::invoke_result_t<Bead, std::size_t>>,
    typename Add = typename dedekind::algebra::semiring_ops<S>::add,
    typename Mult = typename dedekind::algebra::semiring_ops<S>::mult>
  requires dedekind::category::IsSemiring<S, Add, Mult>
constexpr S transfer_chain(Bead bead) {
  return add_fold<Mult>(std::make_index_sequence<L>{},
                        dedekind::category::unit<S>(Mult{}),
                        [&](std::size_t m) { return bead(m); });
}

// The intensional argmax over a finite branch domain is NOT reimplemented here:
// it is `dedekind::sequences::argmax(interval, cost)` (the §3.3 forall-filter),
// applied over the branch interval [0,N) with the bra·ket cost.  See the
// necklace exhibit's `diamond_argmax`.

/** @section transfer__The_Intensional_Extensional_Joint
 *
 *  The secret sauce that turns the general theorem @c R* @c = @c closure(Δ, @c
 *  λS.@c S;R) into an @b executable corollary: the map from an intensional
 *  relation (a predicate over a possibly-infinite carrier, whose @b type grows
 *  under @c ; and @c ∪) to its extensional adjacency matrix (a @b fixed,
 *  type-stable carrier), on which a fixpoint can run.  The extensionality
 *  constraint is spelled out @b in @b the @b type: @ref ext demands the
 *  finite bound @c N (the @c IsExtensional licence), and @ref star only accepts
 *  the resulting @ref SquareMatrix.  So @c R* @c = @c star(ext<N>(R))
 *  type-checks exactly when the carrier is finite; the infinite case is a type
 *  error, not a runtime check --- the Rice wall, made structural.
 */

/** @brief A dense @c N×N semiring matrix --- the extensional adjacency carrier
 *  a relation materialises to.  Finite @c N by construction, hence the
 *  @c IsExtensional witness the star's fixpoint needs.  This @b is @c Mat(S)
 *  (@ref MatNxNV, @c :matnxn), the certified matrix semiring; the alias keeps
 *  the transfer-local spelling while @c ⊕/⊗ and the @c *-closure come from
 *  @c semiring_ops<Mat(S)>, not hand-rolled here. */
export template <typename S, std::size_t N>
using SquareMatrix = MatNxNV<S, N>;

/** @brief Read a relation's @c (i,j) entry, accepting EITHER the two-index
 *  weighted call @c rel(i,j) (a semiring-adjacency arrow) OR the point-free DSL
 *  call @c rel({i,j}) (a @c Set<pair> relation).  This one seam is what lets a
 *  @b typed Ddk relation --- not a raw lambda --- feed @ref ext. */
template <typename Rel>
constexpr auto rel_entry(const Rel& rel, std::size_t i, std::size_t j) {
  if constexpr (std::invocable<const Rel&, std::size_t, std::size_t>)
    return rel(i, j);
  else
    return rel(std::pair<std::size_t, std::size_t>{i, j});
}
template <typename Rel>
using rel_codomain_t = std::remove_cvref_t<decltype(rel_entry(
    std::declval<const Rel&>(), std::size_t{0}, std::size_t{0}))>;

/** @brief @b THE @b JOINT: materialise a @b binary @b endorelation @b on @b a
 *  @b semiring into its dense extensional adjacency @ref SquareMatrix --- the
 *  generic (black-box) fiber of the @c relation→matrix map (§ the paper's
 *  classification table).  @c rel is @c (i,j)@c →@c S over the @b same finite
 *  index carrier @c [0,N) on both sides (hence @b endo, hence @b square), with
 *  the codomain @c S an @c IsSemiring (so @c ⊕/⊗ and thus @ref star are
 *  defined).  The compile-time bound @c N @b is the extensionality constraint:
 *  an infinite relation has no such @c N and cannot form a matrix, so the Rice
 *  wall lives in this signature.  Structured relations (functional, bijective,
 *  rank-1) admit specialised fibers (sparse, orthogonal, low-rank); this is the
 *  base case. */
export template <
    std::size_t N, typename Rel, typename S = rel_codomain_t<Rel>,
    typename Add = typename dedekind::algebra::semiring_ops<S>::add,
    typename Mult = typename dedekind::algebra::semiring_ops<S>::mult>
  requires dedekind::category::IsSemiring<S, Add, Mult>
constexpr SquareMatrix<S, N> ext(const Rel& rel) {
  SquareMatrix<S, N> m{};
  for (std::size_t i = 0; i < N; ++i)
    for (std::size_t j = 0; j < N; ++j)
      m[i][j] = static_cast<S>(rel_entry(rel, i, j));
  return m;
}

/** @brief The Kleene star @c A* @c = @c ⨆ₙ @c Aⁿ @c = @c Δ @c ⊕ @c A @c ⊕ @c A²
 *  @c ⊕ @c … --- @c R* as a @b running corollary of the generic @c closure,
 *  iterating @c M @c ↦ @c Δ @c ⊕ @c M⊗A to its fixpoint on the @b extensional
 *  matrix.  Over @c Bool it is reachability; over @c MaxPlus the longest path
 *  (the algebraic path problem).  Discharges @c FIXME(#786) for @c R* as a
 *  matrix corollary; the @ref SquareMatrix argument is the extensionality the
 *  intensional relation lacked.
 *
 *  @c ⊕/⊗ and @c Δ are @b not hand-rolled: they are @c Mat(S)'s own semiring
 *  operations (@c semiring_ops<Mat(S)> = @c MatPlus / @c MatTimes) and unit
 *  (@ref identity_matrix), so @c star is literally the @c *-closure of the
 *  certified matrix semiring --- the same generic @c closure that computes any
 *  semiring's star, instantiated at @c Mat(S). */
export template <
    std::size_t N, typename S,
    typename Add = typename dedekind::algebra::semiring_ops<S>::add,
    typename Mult = typename dedekind::algebra::semiring_ops<S>::mult>
  requires dedekind::category::IsSemiring<S, Add, Mult>
constexpr SquareMatrix<S, N> star(const SquareMatrix<S, N>& A) {
  using Mat = MatNxNV<S, N>;
  using MatAdd = typename dedekind::algebra::semiring_ops<Mat>::add;
  using MatMult = typename dedekind::algebra::semiring_ops<Mat>::mult;
  return dedekind::category::closure(
      identity_matrix<S, N>(),  // Δ = ⊗-identity of Mat(S)
      [A](const Mat& M) { return MatMult{}(M, A); },               // M ↦ M ⊗ A
      [](const Mat& x, const Mat& y) { return MatAdd{}(x, y); });  // ⊕
}

/** @brief The @b extensional dagger: the transpose @c Aᵀ (swap @c i,j) of an
 *  already-materialised matrix.  The dagger @b itself is @c converse (the
 *  intensional predicate swap @c R°(i,j) @c = @c R(j,i), see the witnesses);
 * this transpose is only its materialised realisation, worth forming when a
 * physical layout is wanted (cache locality) rather than as the operation.  On
 * @c Rel the dagger is @c converse, on a real space the transpose, on a Hilbert
 * space the adjoint; it reverses every arrow, so @c (R°)* @c = @c (R*)° is
 * CPM's
 *  @b backward pass (the latest-start times). */
export template <std::size_t N, typename S>
constexpr SquareMatrix<S, N> transpose(const SquareMatrix<S, N>& A) {
  return A
      .transpose();  // Mat(S) owns the reflection; this is the free spelling
}

/** @section transfer__Witnesses */
namespace detail_transfer {

using dedekind::algebra::MaxPlus;
using MP = MaxPlus<unsigned long long>;

// A diamond bead: two parallel branches with entry→mid weights (a1,b1) as the
// ket, and mid→exit weights (a2,b2) as the bra.  The tropical inner product is
// the bead gain max(a1+a2, b1+b2) — the diamond's parallelism as a bra·ket.
// The ket/bra are plain @c Ket / @c Bra literals (both @c IsArrow), not bespoke
// index→scalar structs.
inline constexpr Ket<MP, 2> v_entry{{MP::of(3), MP::of(5)}};  // 0↦3, 1↦5
inline constexpr Bra<MP, 2> w_exit{{MP::of(5), MP::of(2)}};   // 0↦5, 1↦2
static_assert(dedekind::category::IsArrow<Ket<MP, 2>>);
static_assert(dedekind::category::IsArrow<Bra<MP, 2>>);

// λ = ⟨w|v⟩ = max(3+5, 5+2) = max(8, 7) = 8 — the long branch wins.
inline constexpr MP lambda = inner_product<2>(w_exit, v_entry);
static_assert(lambda == MP::of(8),
              "tropical bra·ket eigenvalue max(3+5, 5+2) = 8.");

// The rank-1 dyad M = |v⟩⟨w| over the tropical ⊗ (= saturating +).
using TropMult = typename dedekind::algebra::semiring_ops<MP>::mult;
inline constexpr OuterProduct<Ket<MP, 2>, Bra<MP, 2>, TropMult> bead{v_entry,
                                                                     w_exit};

// Entry law: M(i,j) = v_i ⊗ w_j (tropical + ).  M(0,0) = 3+5 = 8.
static_assert(bead(0, 0) == MP::of(8), "dyad entry (0,0) = 3 ⊗ 5 = 8.");
static_assert(bead(1, 0) == MP::of(10), "dyad entry (1,0) = 5 ⊗ 5 = 10.");

// The rank-1 collapse, witnessed mechanically: (M·M)(i,j) = λ ⊗ M(i,j).
// M²(0,0) = ⊕_k M(0,k)⊗M(k,0) = max((3+5)+(3+5), (3+2)+(5+5)) = max(16,15) = 16
//         = λ ⊗ M(0,0) = 8 + 8 = 16.  The transfer power never iterates.
static_assert(matmul_entry<2>(bead, bead, 0, 0) ==
                  TropMult{}(lambda, bead(0, 0)),
              "rank-1 collapse M² = λ·M at (0,0): 16 = 8 ⊗ 8.");
static_assert(matmul_entry<2>(bead, bead, 1, 1) ==
                  TropMult{}(lambda, bead(1, 1)),
              "rank-1 collapse M² = λ·M at (1,1).");
static_assert(matmul_entry<2>(bead, bead, 0, 1) ==
                  TropMult{}(lambda, bead(0, 1)),
              "rank-1 collapse M² = λ·M at (0,1) — off-diagonal.");
static_assert(eigenvalue<2>(bead) == lambda,
              "eigenvalue(M) reads λ = ⟨w|v⟩ off the dyad's factors.");

// ── The A′DA / bra·D·ket quadratic form, LA-native (#946).  This witness has
// the SAME SHAPE as the Frobenius-spider composite @c Δ†∘(⊗)∘Δ (copy the
// input, run a diagonal middle, fold), assembled from EXISTING :transfer /
// :diagonal parts:
//   copy   = reuse the ket @c a on BOTH legs (the input, copied);
//   middle = the diagonal @c D|a⟩, built as the diagonal RULE times the vector
//            (@c diagonal_product_rule = the diagonal-matvec Hadamard);
//   fold   = @c inner_product, the ⊕-fold over the two legs.
// So ⟨a|D|a⟩ = ⊕_k a_k ⊗ (D_k ⊗ a_k) = Σ_k D_k·a_k².  It GENERALISES the
// @c eigenvalue() witness above: there the middle is the rank-1 dyad and D=I
// (λ = ⟨w|v⟩); here the middle is a genuine diagonal D, so the value is the
// quadratic form.  Carrier: @c unsigned int = ℤ/2^w, a CERTIFIED IsSemiring
// (its native +/× are associative modular ops, unlike @c int whose overflow is
// not a magma) --- the smallest sound ring for a Σ D_i·a_i² value witness.
//
// HONEST SCOPE.  This is a QUADRATIC-FORM realisation of the A′DA shape, NOT
// literally @c dedekind::category::Intersect.  @c Intersect is an endomorphism
// @c A→A whose merge is the equality dagger @c δ†; @c ⟨a|D|a⟩ is a SCALAR and
// @c inner_product is a weighted ⊕-fold, not that equality merge.  The genuine
// cross-layer identity, where the LA layer SATISFIES the category
// @c Tensor / @c Intersect concept (a typed SCFA bridge), is the harder #951;
// THIS only exhibits the shape natively in linear_algebra.
struct QuadDiagRule {  // D = diag(5, 7), an IsArrow index → scalar
  using Domain = std::size_t;
  using Codomain = unsigned;
  constexpr unsigned operator()(std::size_t i) const {
    return i == 0 ? 5u : 7u;
  }
};
inline constexpr Ket<unsigned, 2> qa{{2u, 3u}};               // |a⟩ = Δ's copy
inline constexpr Diagonal<dim_finite<2>, QuadDiagRule> qD{};  // the middle D
// D|a⟩ = the ⊗ leg, the diagonal rule times the vector (existing LA part).
inline constexpr diagonal_product_rule<QuadDiagRule, Ket<unsigned, 2>> qDa{
    qD.rule, qa};
static_assert(dedekind::category::IsArrow<std::remove_cvref_t<decltype(qDa)>>,
              "the scaled leg D|a⟩ is an arrow (index → scalar).");
// A′DA shape: ⟨a|D|a⟩ = Σ_i D_i·a_i² = 5·2² + 7·3² = 20 + 63 = 83.
static_assert(
    inner_product<2>(qa, qDa) == 83u,
    "the LA-native A′DA quadratic form ⟨a|D|a⟩ = Σ D_i·a_i² = 5·4 + 7·9 = 83.");
// The D=I face is eigenvalue()'s bare bra·ket: ⟨a|a⟩ = Σ a_i² = 4 + 9 = 13.
static_assert(inner_product<2>(qa, qa) == 13u,
              "D=I face: ⟨a|a⟩ = Σ a_i² = 13, the spider's identity middle.");

// (The intensional, IsSet-valued, tie-honest argmax over the branches is
// `dedekind::sequences::argmax`; it is exercised in materialise_test and the
// necklace exhibit, not reimplemented here.)

// transfer_chain: a length-3 chain of the uniform bead gain λ=8 closes to
// λ⊗λ⊗λ = 8+8+8 = 24 — a structured ⊗-fold, one scalar of memo.
static_assert(transfer_chain<3>([](std::size_t) { return lambda; }) ==
                  MP::of(24),
              "transfer_chain ⊗-folds three λ=8 beads to 24.");

// The choice of semiring is the choice of problem.  Over 𝔹 the SAME bra·ket
// is reachability: ⊕_k (w_k ∧ v_k) — is there a branch present end to end?
// Again plain Ket/Bra literals: v both branches present, w only the k=0 branch.
inline constexpr Ket<bool, 2> v_present{{true, true}};
inline constexpr Bra<bool, 2> w_first{{true, false}};
static_assert(inner_product<2>(w_first, v_present),
              "𝔹 bra·ket = reachability: some branch is present end to end.");

// ── R* as a MATRIX corollary of closure: the intensional→extensional joint
// made executable.  The relations here are @b typed Ddk carriers, not raw
// lambdas: a bool edge relation is a @c Set<pair> (the DSL @c converse and the
// four-property traits attach to it), and its adjacency is minted by
// @ref ext.  R* = star(ext<N>(R)).
using Idx2 = std::pair<std::size_t, std::size_t>;

/** @brief The path DAG's edge relation @c i → i+1, a NAMED predicate carrier
 *  (un-lambda'd, so it is a typed relation the DSL converse and relation traits
 *  attach to). */
struct EdgeSucc {
  template <typename Pair>
  constexpr bool operator()(const Pair& p) const {
    return static_cast<std::size_t>(p.second) ==
           static_cast<std::size_t>(p.first) + 1;
  }
};
inline constexpr auto path_rel = dedekind::sets::Comprehension<
    dedekind::sets::𝔸<Idx2, dedekind::category::Boole>, EdgeSucc>{EdgeSucc{}};
static_assert(dedekind::relational::is_relation(path_rel),
              "path_rel is a Ddk relation: an IsSet on a product domain.");

// Over 𝔹 the star is REACHABILITY, R*[i][j] = (i ≤ j).
inline constexpr auto Bstar = star<4>(ext<4>(path_rel));
static_assert(Bstar[0][0], "reflexive: Δ ⊆ R* (0 reaches 0).");
static_assert(Bstar[0][3], "transitive: 0 reaches 3 along the path.");
static_assert(!Bstar[3][0], "acyclic: 3 does not reach 0.");

// Over MaxPlus with unit edges the SAME star is the LONGEST path (the algebraic
// path problem) — one semiring apart.  A WEIGHTED (semiring-valued) relation is
// not a bool Set<pair>; it is Mat(S)'s vocabulary, so a named @c (i,j)→MP
// adjacency carrier.
using TropAdd = typename dedekind::algebra::semiring_ops<MP>::add;
inline constexpr MP mp_bot = dedekind::category::unit<MP>(TropAdd{});
struct WeightedUnitPath {
  constexpr MP operator()(std::size_t i, std::size_t j) const {
    return (j == i + 1) ? MP::of(1) : mp_bot;
  }
};
inline constexpr WeightedUnitPath wpath{};
inline constexpr auto Tstar = star<4>(ext<4>(wpath));
static_assert(Tstar[0][3] == MP::of(3),
              "MaxPlus star = longest path: 0→1→2→3 costs 3.");
static_assert(Tstar[3][0] == mp_bot, "unreachable = the ⊕-identity.");

// ── The DAGGER, two vocabularies.  On a WEIGHTED relation it is the matrix
// TRANSPOSE (the real-space form of the converse): CPM's BACKWARD pass is the
// closure of the transposed adjacency, and equals the transposed forward star,
// (R°)* = (R*)°.  A fact of Mat(S): the *-closure commutes with transpose (over
// MaxPlus these are the latest-start times to the sink).
static_assert(star<4>(ext<4>(wpath).transpose()) == transpose(Tstar),
              "backward pass = the dagger's closure: (R°)* = (R*)°.");

// ── UNITARY via the Rel DAGGER.  On a BOOL relation the dagger IS the DSL
// @c converse (the intensional coordinate swap, @ref
// dedekind::sets::converse), no transfer-local lambda.  A permutation's
// converse is its inverse: P° ; P = Δ.  perm is the cyclic shift, a genuine Ddk
// relation; the relative product is read at the 𝔹 matrix level (materialise
// both, ⊕/⊗ over 𝔹).  Component A's "converse = transpose = adjoint = inverse"
// as one fact; the critical path (a unique optimum) is exactly such a
// permutation.
struct CyclicShift {
  template <typename Pair>
  constexpr bool operator()(const Pair& p) const {
    return static_cast<std::size_t>(p.second) ==
           (static_cast<std::size_t>(p.first) + 1) % 4;
  }
};
inline constexpr auto perm_rel = dedekind::sets::Comprehension<
    dedekind::sets::𝔸<Idx2, dedekind::category::Boole>, CyclicShift>{
    CyclicShift{}};
static_assert(dedekind::relational::is_relation(perm_rel),
              "perm_rel is a Ddk relation: the cyclic-shift permutation.");
inline constexpr auto Pmat = ext<4>(perm_rel);
inline constexpr auto PdaggerMat =
    ext<4>(dedekind::relational::converse(perm_rel));
// ── The cyclic shift is UNITARY, read off by the GENERIC dagger surface
// (dedekind::category, :involution) --- not a bespoke loop.  Three facts:
using PMat = std::remove_cvref_t<decltype(Pmat)>;  // Mat(𝔹), 4×4
using PDagger = TransposeF<bool, 4>;               // the dagger functor
using PMatMult =
    typename dedekind::algebra::semiring_ops<PMat>::mult;  // Mat(𝔹)'s ⊗

// (1) the transpose is a dagger on Mat(𝔹), whose ∧ commutes:
static_assert(dedekind::category::IsDagger<PDagger, PMat, PMatMult>,
              "transpose is a dagger: Aᵀᵀ = A and (AB)ᵀ = BᵀAᵀ.");

// (2) the intensional dagger (converse R°) and the extensional one (Aᵀ) agree
//     once materialised --- ONE dagger, two spellings:
static_assert(PDagger{}(Pmat) == PdaggerMat,
              "converse materialised IS transpose: R° and Aᵀ are one dagger.");

// (3) the dagger IS the inverse: P°·P = Δ AND P·P° = Δ, by the generic
// predicate
//     dedekind::category::is_unitary --- the SAME predicate that reads as
//     orthogonal (Mat(ℝ)) or unitary (Mat(ℂ)), the real/complex face of the one
//     law.  Value-level (Pmat is a value, not a singleton type): unitarity is a
//     property of the ARROW, not the type (see :involution).
static_assert(dedekind::category::is_unitary<PDagger, PMatMult>(Pmat),
              "the cyclic shift is UNITARY: P° ; P = Δ and P ; P° = Δ "
              "(converse IS inverse), via the generic dagger predicate.");

}  // namespace detail_transfer

}  // namespace dedekind::linear_algebra

// ── IsUnitary is a @b computed predicate, NOT a registration.  Textbook: a
// transformation is unitary iff it has a dagger (converse / transpose /
// adjoint, a contravariant involution --- @c IsDagger) and that dagger IS its
// inverse
// (@f$f^\dagger \circ f = \mathrm{id}@f$).  The dagger surface that makes this
// one law across Rel / matrices / Hilbert now lives in @c dedekind::category
// (@c :involution): the @c is_isometry / @c is_coisometry / @c is_unitary
// predicates and the @c IsDagger / @c IsIsometry / @c IsUnitary concepts. There
// is @b no per-carrier @c is_unitary trait to register (a registration, even
// one bound to a proof, can drift out of sync with the thing it claims); the
// fact is
// @b read @b off directly.  The witnesses in @c detail_transfer above discharge
// it for the cyclic-shift permutation: its dagger (the DSL converse, =
// transpose over 𝔹) is a certified @c IsDagger, and @c is_unitary confirms P° ;
// P = Δ and P ; P° = Δ --- the same predicate reads as orthogonal over Mat(ℝ).
// Two open follow-ups: (a) lift the dagger carriers into the @c :morphism arrow
// surface so @c IsIsometry @f$\Rightarrow@f$ split mono / @c IsUnitary
// @f$\Rightarrow@f$ @c IsIsomorphism becomes real subsumption (register
// @c inverse(f) = f†); (b) a @b singleton matrix-morphism carrier would let the
// @c IsUnitary @b concept (not just the predicate) bite here --- see
// @c :involution on why unitarity is a value property.
