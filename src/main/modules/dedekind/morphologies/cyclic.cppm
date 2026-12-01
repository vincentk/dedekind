/**
 * @file dedekind/morphologies/cyclic.cppm
 * @partition :cyclic
 * @brief Cyclic-morphology carriers and their concept witnesses.
 *
 * @copyright 2026 The Dedekind Authors
 * Licensed under the Apache License, Version 2.0.
 *
 * @section cyclic__Scope
 * Hosts the concrete cyclic-morphology carriers:
 *
 *   - @c CyclicRing<T, N>      — minimal int-backed
 * @f$\mathbb{Z}/N\mathbb{Z}@f$ experiment (kept for the existing test).
 *   - @c Modular<N>            — the canonical finite cyclic ring
 *                                @f$\mathbb{Z}/N\mathbb{Z}@f$ (relocated
 *                                from @c category:species; see #378); a
 *                                field exactly when @c is_prime(N), decided
 *                                by the compiler.
 *   - @c 𝔽ₚ                    — @c Modular<2^64 - 59>, the largest prime
 *                                field of a machine word (#1019).
 *
 * Both carriers expose the operational @c morphologies::IsCyclic
 * shape (@c Domain, @c generator(), @c successor()).  Only
 * @c Modular<N> is additionally registered with the axiomatic
 * @c dedekind::category::IsCyclicGroup<Modular<N>,
 * std::plus<Modular<N>>> via the trait specialisations below; the
 * complementary pairing is documented in @c morphologies:archimedean
 * alongside @c IsCyclic itself.
 *
 * @note "Matematik esas olarak sabır olayıdır. Belleyerek değil keşfederek
 * anlamak gerekir." — Cahit Arf, Turkish Wikiquote. [Trans: "Mathematics is
 * essentially a matter of patience. One must understand by discovering, not by
 * memorizing."]
 */
module;

#include <bit>      // std::has_single_bit (N | 2^w gate on the congruence)
#include <compare>  // constant_order: residues as a term's constants (#884)
#include <concepts>
#include <cstddef>      // for std::size_t (cyclic_order_v specialisation)
#include <cstdint>      // std::uint64_t (primality)
#include <functional>   // for std::plus, std::multiplies
#include <limits>       // for std::numeric_limits (cyclic_order guard)
#include <stdexcept>    // std::domain_error (0 has no inverse)
#include <type_traits>  // for std::true_type, std::integral_constant

export module dedekind.morphologies:cyclic;

import dedekind.category;
import dedekind.sets;    // 𝔸: GF_p, the field's universe
import dedekind.algebra; // quotient_congruence / IsCongruenceQuotient (H-leg)
import :archimedean;  // for IsCyclic / IsCyclicRing concepts (audit witnesses)

namespace dedekind::morphologies {

/**
 * @class CyclicRing
 * @brief Minimal int-backed @f$\mathbb{Z}/N\mathbb{Z}@f$ carrier from
 *        the experimental reintegration phase.  Retained for parity
 *        with the existing test; @c Modular<N> below is the broader
 *        (auto-typed N) replacement.
 */
export template <std::integral T, T N>
class CyclicRing {
 public:
  using machine_type = T;
  using Domain = T;

  constexpr explicit CyclicRing(T v) : value_(normalize(v)) {}

  static constexpr T successor(T a) { return normalize(a + 1); }
  static constexpr T generator() { return normalize(1); }

  constexpr operator T() const { return value_; }

  friend constexpr CyclicRing operator+(CyclicRing a, CyclicRing b) {
    return CyclicRing{static_cast<T>(a.value_ + b.value_)};
  }

  friend constexpr CyclicRing operator*(CyclicRing a, CyclicRing b) {
    return CyclicRing{static_cast<T>(a.value_ * b.value_)};
  }

 private:
  static constexpr T normalize(T v) {
    const T m = v % N;
    return m < 0 ? static_cast<T>(m + N) : m;
  }

  T value_;
};

namespace detail_modular {
/** @brief @f$ab \bmod n@f$, through a 128-bit product. */
constexpr std::uint64_t mul_mod(std::uint64_t a, std::uint64_t b,
                                std::uint64_t n) {
  return static_cast<std::uint64_t>(static_cast<unsigned __int128>(a) * b % n);
}
/** @brief @f$b^e \bmod n@f$, by squaring. */
constexpr std::uint64_t pow_mod(std::uint64_t b, std::uint64_t e,
                                std::uint64_t n) {
  std::uint64_t r = 1 % n;
  for (b %= n; e != 0; e >>= 1) {
    if ((e & 1) != 0) r = mul_mod(r, b, n);
    b = mul_mod(b, b, n);
  }
  return r;
}
/** @brief Whether @c a witnesses that the odd @c n is composite, with
 *  @f$n - 1 = d \cdot 2^s@f$, @c d odd. */
constexpr bool witnesses_composite(std::uint64_t a, std::uint64_t d, unsigned s,
                                   std::uint64_t n) {
  std::uint64_t x = pow_mod(a, d, n);
  if (x == 1 || x == n - 1) return false;
  for (unsigned r = 1; r < s; ++r) {
    x = mul_mod(x, x, n);
    if (x == n - 1) return false;
  }
  return true;
}
}  // namespace detail_modular

/** @brief Whether @c n is prime: Miller--Rabin with the first twelve primes
 *  as witnesses, which decides every 64-bit @c n (J. Sorenson and J. Webster,
 *  "Strong pseudoprimes to twelve prime bases", Math. Comp. 86 (2017),
 *  985--1003).  @c constexpr, so a modulus in a type is certified by the
 *  compiler.  @param n the candidate.  @return whether @c n is prime. */
export constexpr bool is_prime(std::uint64_t n) {
  constexpr std::uint64_t witnesses[] = {2,  3,  5,  7,  11, 13,
                                         17, 19, 23, 29, 31, 37};
  if (n < 2) return false;
  for (const std::uint64_t p : witnesses)
    if (n % p == 0) return n == p;
  std::uint64_t d = n - 1;
  unsigned s = 0;
  for (; (d & 1) == 0; d >>= 1) ++s;
  for (const std::uint64_t a : witnesses)
    if (detail_modular::witnesses_composite(a, d, s, n)) return false;
  return true;
}

/**
 * @section cyclic__The_Modular_Species
 * @brief @f$\mathbb{Z}/N\mathbb{Z}@f$ as a total finite cyclic ring.
 *
 * @details Relocated from @c dedekind.category:species into
 * @c dedekind.morphologies:cyclic to live alongside the @c IsCyclic
 * concept and its sibling carriers.  The type satisfies both
 * @c morphologies::IsCyclic (via the @c Domain / @c generator() /
 * @c successor() member API) and
 * @c dedekind::category::IsCyclicGroup<Modular<N>, std::plus<Modular<N>>>
 * (via the trait specialisations below).
 */
export template <auto N>
struct Modular {
  static_assert(std::integral<decltype(N)>,
                "Modulus must be of an integral type.");
  static_assert(N > 0, "Modulus must be positive.");
  using machine_type = decltype(N);
  using Domain = Modular;
  /** @brief The modulus N, as a value. */
  static constexpr machine_type modulus = N;

  static_assert(sizeof(machine_type) <= sizeof(std::uint64_t),
                "Modulus must fit 64 bits.");

  // Wide intermediate for arithmetic so that @c (a.value + b.value) and
  // @c (a.value * b.value) don't overflow before the @c % N reduction: 64
  // bits while @c (N-1)^2 fits them, 128 bits beyond (up to the largest
  // 64-bit modulus).
  using wide_type =
      std::conditional_t<(N == 1 ||
                          static_cast<std::uint64_t>(N - 1) <=
                              std::numeric_limits<std::uint64_t>::max() /
                                  static_cast<std::uint64_t>(N - 1)),
                         unsigned long long, unsigned __int128>;

  machine_type value;

  // Constructor normalises into @f$[0, N)@f$.  For signed
  // @c machine_type, @c (-1 % N) yields @c -1 in C++; we shift the
  // result back into the canonical range so @c operator== respects
  // @f$\mathbb{Z}/N\mathbb{Z}@f$ semantics.
  // Default to 0, the additive identity; also lets @c Modular<N>{} name the
  // carrier as a value (e.g. the scout sugar @c element<ℕ> @c % @c
  // Modular<N>{}).
  explicit constexpr Modular(machine_type v = 0) : value(normalize(v)) {}

  // morphologies::IsCyclic shape API: 1 generates Z/NZ; successor
  // walks the chain.
  static constexpr Modular generator() { return Modular(1); }
  static constexpr Modular successor(Modular a) { return a + Modular(1); }

  // Total Addition: (a + b) mod N --- widened intermediate avoids
  // overflow on narrow machine_type.
  constexpr friend Modular operator+(Modular a, Modular b) {
    const wide_type sum =
        static_cast<wide_type>(a.value) + static_cast<wide_type>(b.value);
    return Modular(static_cast<machine_type>(sum % static_cast<wide_type>(N)));
  }

  // Total Subtraction: (a - b) mod N --- ℤ/N is an abelian GROUP under +, so
  // subtraction is total (a + (-b)).  Computed as (a + N - b) mod N with a
  // widened intermediate so it is correct and underflow-free on an UNSIGNED
  // machine_type (a.value, b.value are already in [0, N), so a + N - b lies in
  // (0, 2N)).
  constexpr friend Modular operator-(Modular a, Modular b) {
    const wide_type diff = static_cast<wide_type>(a.value) +
                           static_cast<wide_type>(N) -
                           static_cast<wide_type>(b.value);
    return Modular(static_cast<machine_type>(diff % static_cast<wide_type>(N)));
  }

  // Total Multiplication: (a * b) mod N --- widened intermediate
  // avoids overflow on narrow machine_type.
  constexpr friend Modular operator*(Modular a, Modular b) {
    const wide_type prod =
        static_cast<wide_type>(a.value) * static_cast<wide_type>(b.value);
    return Modular(static_cast<machine_type>(prod % static_cast<wide_type>(N)));
  }

  /** @brief The multiplicative inverse on a prime modulus, @f$a^{N-2}@f$
   *  (Fermat): ℤ/p is the field 𝔽ₚ.
   *  @return the element whose product with this one is 1.
   *  @throws std::domain_error for 0, which has no inverse. */
  constexpr Modular inverse() const
    requires(is_prime(static_cast<std::uint64_t>(N)))
  {
    if (value == 0) throw std::domain_error("0 has no inverse in a field");
    return Modular(static_cast<machine_type>(detail_modular::pow_mod(
        static_cast<std::uint64_t>(value), static_cast<std::uint64_t>(N) - 2,
        static_cast<std::uint64_t>(N))));
  }
  /** @brief Division on a prime modulus: multiplication by the inverse.
   *  @return @f$a \cdot b^{-1}@f$.
   *  @throws std::domain_error when @c b is 0. */
  constexpr friend Modular operator/(Modular a, Modular b)
    requires(is_prime(static_cast<std::uint64_t>(N)))
  {
    return a * b.inverse();
  }

  // Equality as a subobject classifier.
  constexpr friend bool operator==(Modular a, Modular b) {
    return a.value == b.value;
  }
  /** @brief The structural order of residues as constants of a term (#884,
   *  @c canonical's sort key): their stored representatives compared.  No
   *  order of the ring: @c ℤ/N has none compatible with its operations. */
  constexpr friend std::weak_ordering constant_order(Modular a, Modular b) {
    return a.value <=> b.value;
  }

 private:
  static constexpr machine_type normalize(machine_type v) {
    const machine_type m = v % N;
    if constexpr (std::signed_integral<machine_type>) {
      return m < 0 ? static_cast<machine_type>(m + N) : m;
    } else {
      return m;
    }
  }
};

/**
 * @struct Congruence
 * @brief The residue-class predicate @f$x \equiv R \pmod N@f$: the
 *        characteristic map of the fiber of the reduction
 *        @f$\mathbb{Z} \twoheadrightarrow \mathbb{Z}/N\mathbb{Z} =@f$
 *        @c Modular<N> over the residue @c R.
 *
 * @details @c isEven is @c Congruence<2,0>.  Because the predicate factors
 * through the @b finite quotient @c Modular<N> (the reduction is the
 * @c Modular<N> constructor), a quantifier over an @b infinite carrier reduces
 * to exhausting the @c N residues: @f$\exists@f$ and @f$\forall@f$ both become
 * decidable in finite time (see the @c sets:quantifier finite-carrier path and
 * the numbers-level @c 𝔸<NatExpr> bridge).  The modulus @c N is carried in
 * the type, so the compiler sees the quotient; an opaque lambda could not.
 *
 * It is a characteristic morphism (@c IsPredicate): @c Domain is the integer
 * the reduction consumes, @c Codomain is @c bool.  FIXME(#797): @c % may later
 * subsume into a factor-through-quotient combinator (§3 morphisms / §4
 * quotients).
 */
export template <auto N, decltype(N) R = decltype(N){}>
struct Congruence {
  using Domain = decltype(N);  // the integer the reduction consumes
  using Codomain = bool;       // membership truth
  template <typename X>
  constexpr bool operator()(const X& x) const {
    return Modular<N>{static_cast<typename Modular<N>::machine_type>(x)} ==
           Modular<N>{R};
  }
};

// Congruence factors through the finite quotient Modular<N>: witnessed at the
// lowest rung, on the reduction alone (no quantifier machinery yet).
// Modular subtraction (the abelian group's inverse): total, wraps correctly,
// and is the additive inverse of +  (a - b) + b = a  on ℤ/N.
static_assert(Modular<8u>{2} - Modular<8u>{5} == Modular<8u>{5},
              "2 - 5 = -3 ≡ 5 (mod 8): subtraction wraps (no unsigned "
              "underflow).");
static_assert(Modular<8u>{5} - Modular<8u>{2} == Modular<8u>{3}, "5 - 2 = 3.");
static_assert((Modular<8u>{3} - Modular<8u>{7}) + Modular<8u>{7} ==
                  Modular<8u>{3},
              "(a - b) + b = a: subtraction is the group inverse of +.");

static_assert(Congruence<2, 0>{}(4u), "4 ≡ 0 (mod 2): even.");
static_assert(!Congruence<2, 0>{}(3u), "3 ≢ 0 (mod 2): odd.");
static_assert(dedekind::category::IsPredicate<Congruence<2, 0>>,
              "Congruence is a characteristic morphism (IsPredicate).");

/**
 * @struct ModularCongruence
 * @brief The @b binary congruence relation @f$x \equiv y \pmod N@f$ on the
 *        integer carrier: the kernel of the reduction
 *        @f$\mathbb{Z} \twoheadrightarrow \mathbb{Z}/N\mathbb{Z} =@f$
 *        @c Modular<N>.
 *
 * @details Where @c Congruence<N,R> is the @b unary residue-class predicate
 *          (the fiber over @c R), @c ModularCongruence<N> is the @b equivalence
 *          relation whose quotient @b is @c Modular<N> --- the relation the
 *          H-leg rides (@c IsCongruenceQuotient, @c :algebra::quotient).  It is
 *          a genuine congruence for @c + and @c × (@f$x \equiv x' \wedge y
 *          \equiv y' \Rightarrow x{+}y \equiv x'{+}y'@f$), so @c Modular<N> is
 *          witnessed relationally as @f$V/({\equiv}\bmod N)@f$ --- the
 *          non-trivial companion to the @c int/(=) diagonal witness upstream.
 */
export template <auto N>
struct ModularCongruence {
  using machine_type = typename Modular<N>::machine_type;
  constexpr bool operator()(machine_type a, machine_type b) const {
    return Modular<N>{a} == Modular<N>{b};
  }
};

/** @brief The @c i-th element of @c Modular<N> for a bounded search
 *  (@c sets:spans' @c search_value): the symmetric representatives in order of
 *  size, 0, 1, −1, 2, −2, …  @param i the index. */
export template <auto N>
constexpr Modular<N> nth_value(std::type_identity<Modular<N>>,
                               std::uint64_t i) {
  using M = typename Modular<N>::machine_type;
  const Modular<N> m{
      static_cast<M>(((i + 1) / 2) % static_cast<std::uint64_t>(N))};
  return i % 2 == 1 ? m : Modular<N>{0} - m;
}

}  // namespace dedekind::morphologies

namespace dedekind::category {

/** @section cyclic__Distributivity_and_Invertibility */

/** @brief Rule (H): in ℤ/N, @c × distributes over @c +, @b inferred from
 *  ℤ's law.
 *  @details Derivation.  Reduction modulo @c N, @c ρ : ℤ → ℤ/N, is onto and
 *  a ring homomorphism: @c ρ(a+b) = @c ρ(a)+ρ(b) and @c ρ(a·b) =
 *  @c ρ(a)·ρ(b), which is how @c Modular<N> computes, on representatives.
 *  Given @c x, @c y, @c z in ℤ/N, choose @c a, @c b, @c c in ℤ with
 *  @c ρ(a) = x, @c ρ(b) = y, @c ρ(c) = z.  Then
 *  @c x·(y+z) = @c ρ(a)·ρ(b+c) = @c ρ(a·(b+c)) = @c ρ(a·b + a·c) =
 *  @c ρ(a)·ρ(b) + ρ(a)·ρ(c) = @c x·y + x·z, the middle step being ℤ's
 *  distributivity.  A homomorphic image keeps every identity of its source
 *  (Birkhoff's HSP theorem, H).  The premise read is ℤ's law at
 *  @c sets::IntExpr; that @c Modular<N> computes ℤ/N on representatives is
 *  its definition (the sum, difference and product are taken in a type wide
 *  enough not to overflow, then reduced), stated here and not read; ℤ/N's
 *  own law is no longer declared.  @tparam N the
 *  modulus. */
template <auto N>
struct infers_distributive<dedekind::morphologies::Modular<N>,
                           std::multiplies<dedekind::morphologies::Modular<N>>,
                           std::plus<dedekind::morphologies::Modular<N>>>
    : std::bool_constant<distributes_v<
          dedekind::sets::IntExpr<>, std::multiplies<dedekind::sets::IntExpr<>>,
          std::plus<dedekind::sets::IntExpr<>>>> {};
/** @brief The same, at the transparent function objects. */
template <auto N>
struct infers_distributive<dedekind::morphologies::Modular<N>,
                           std::multiplies<>, std::plus<>>
    : std::bool_constant<
          distributes_v<dedekind::morphologies::Modular<N>,
                        std::multiplies<dedekind::morphologies::Modular<N>>,
                        std::plus<dedekind::morphologies::Modular<N>>>> {};
static_assert(
    !is_distributive_v<dedekind::morphologies::Modular<8u>,
                       std::multiplies<dedekind::morphologies::Modular<8u>>,
                       std::plus<dedekind::morphologies::Modular<8u>>> &&
        IsDistributive<dedekind::morphologies::Modular<8u>,
                       std::multiplies<dedekind::morphologies::Modular<8u>>,
                       std::plus<dedekind::morphologies::Modular<8u>>> &&
        IsDistributive<dedekind::morphologies::Modular<8u>, std::multiplies<>,
                       std::plus<>>,
    "ℤ/8's distributivity is inferred from ℤ's (H), not declared");

template <auto N>
inline constexpr bool
    is_invertible_v<dedekind::morphologies::Modular<N>,
                    std::plus<dedekind::morphologies::Modular<N>>> = true;

template <auto N>
inline constexpr bool
    is_invertible_v<dedekind::morphologies::Modular<N>, std::plus<>> = true;

// Every nonzero element is a unit exactly when N is prime: ℤ/p is the field
// 𝔽ₚ, decided by the compiler (zero is excluded by convention, as for 𝔽₂).
template <auto N>
inline constexpr bool
    is_invertible_v<dedekind::morphologies::Modular<N>,
                    std::multiplies<dedekind::morphologies::Modular<N>>> =
        dedekind::morphologies::is_prime(static_cast<std::uint64_t>(N));

template <auto N>
inline constexpr bool
    is_invertible_v<dedekind::morphologies::Modular<N>, std::multiplies<>> =
        dedekind::morphologies::is_prime(static_cast<std::uint64_t>(N));

/** @section cyclic__Symmetry_Axioms */

template <auto N>
struct is_associative<dedekind::morphologies::Modular<N>,
                      std::plus<dedekind::morphologies::Modular<N>>>
    : std::true_type {};

template <auto N>
struct is_commutative<dedekind::morphologies::Modular<N>,
                      std::plus<dedekind::morphologies::Modular<N>>>
    : std::true_type {};

template <auto N>
struct is_associative<dedekind::morphologies::Modular<N>,
                      std::multiplies<dedekind::morphologies::Modular<N>>>
    : std::true_type {};

template <auto N>
struct is_commutative<dedekind::morphologies::Modular<N>,
                      std::multiplies<dedekind::morphologies::Modular<N>>>
    : std::true_type {};

template <auto N>
struct is_periodic<dedekind::morphologies::Modular<N>,
                   std::plus<dedekind::morphologies::Modular<N>>>
    : std::true_type {};

template <auto N>
struct is_periodic<dedekind::morphologies::Modular<N>,
                   std::multiplies<dedekind::morphologies::Modular<N>>>
    : std::true_type {};

// ℤ/N is an abelian group under +, so a − b = a + (−b) is total too.
template <auto N>
struct is_periodic<dedekind::morphologies::Modular<N>,
                   std::minus<dedekind::morphologies::Modular<N>>>
    : std::true_type {};

/** @section cyclic__Identities */

template <auto N>
struct unit_trait<dedekind::morphologies::Modular<N>,
                  std::plus<dedekind::morphologies::Modular<N>>> {
  using value_type = dedekind::morphologies::Modular<N>;
  static constexpr value_type value = value_type{0};
};

template <auto N>
struct unit_trait<dedekind::morphologies::Modular<N>,
                  std::multiplies<dedekind::morphologies::Modular<N>>> {
  using value_type = dedekind::morphologies::Modular<N>;
  static constexpr value_type value = value_type{1};
};

/** @section cyclic__Atlas_Registration: Modular<N> */

export template <auto N>
struct SpeciesTraits<dedekind::morphologies::Modular<N>> {
  using Domain = dedekind::morphologies::Modular<N>;
  using machine_type = decltype(N);

  /** @section cyclic__Algebraic_Facts */
  template <typename Op>
  static constexpr bool is_associative_v = true;

  template <typename Op>
  static constexpr bool is_commutative_v = true;

  // Both ops are idempotent ONLY if N=1 (trivial ring).
  template <typename Op>
  static constexpr bool is_idempotent_v = (N == 1);

  static constexpr Domain identity = Domain(0);

  static constexpr bool is_distributive = true;

  /** @section cyclic__Prime_Field: ℤ/p is the Galois field 𝔽ₚ, of order p,
   *  under its own + and ·. */
  template <typename Add, typename Mult>
  static constexpr bool is_galois_field_v =
      std::same_as<Add, std::plus<Domain>> &&
      std::same_as<Mult, std::multiplies<Domain>> &&
      dedekind::morphologies::is_prime(static_cast<std::uint64_t>(N));
  template <typename Add, typename Mult>
  static constexpr std::size_t galois_order_v =
      is_galois_field_v<Add, Mult> ? static_cast<std::size_t>(N) : 0;
};

/** @section cyclic__IsCyclicGroup_witness */

// Modular<N> under std::plus is the archetypal cyclic group
// @f$\mathbb{Z}/N\mathbb{Z}@f$, generated by 1.  Order is N.
template <auto N>
struct is_cyclic_group<dedekind::morphologies::Modular<N>,
                       std::plus<dedekind::morphologies::Modular<N>>>
    : std::true_type {};

// Cyclic order is N when N fits in std::size_t; otherwise we report
// 0 (the same sentinel used elsewhere for "finite but order not
// representable as std::size_t" --- see `cyclic_order` in :total).
template <auto N>
struct cyclic_order<dedekind::morphologies::Modular<N>,
                    std::plus<dedekind::morphologies::Modular<N>>>
    : std::integral_constant<std::size_t,
                             (N <= std::numeric_limits<std::size_t>::max())
                                 ? static_cast<std::size_t>(N)
                                 : std::size_t{0}> {};

/** @section cyclic__Modular_Is_A_Congruence_Quotient
 *  @c Modular<N> @c = @c V/({\equiv}\bmod N) @b for @c N @b a @b power @b of
 *  @b two: on the machine carrier @c V @c = @c unsigned @c = @c ℤ/2^w, the
 * mod-N relation @c ModularCongruence<N> is a genuine @c IsCongruence for the
 *  @b native @c + and @c × @b iff @c N @c | @c 2^w (Copilot #803).  For such N
 *  the H-leg's @b relational reading fires (@c IsCongruenceQuotient,
 *  @c :algebra::quotient); for @c N ∤ 2^w it is honestly withheld --- those
 *  moduli quotient @b abstract @c ℤ, not the machine carrier, and there is no
 *  total-@c ℤ machine carrier to host them (every one wraps or saturates).
 *  @c Modular<N> certifies its own (total, wraparound) species traits @b
 *  directly above --- it does @b not propagate them from the non-total integer
 *  carrier @c V --- so this is the congruence @b witness only, deliberately
 *  decoupled from @c quotient_algebra_base.  The non-trivial companion to the
 *  @c int/(=) diagonal witness in @c :algebra::quotient. */

template <auto N>
inline constexpr bool
    is_reflexive_v<typename dedekind::morphologies::Modular<N>::machine_type,
                   dedekind::morphologies::ModularCongruence<N>> = true;
template <auto N>
inline constexpr bool
    is_symmetric_v<typename dedekind::morphologies::Modular<N>::machine_type,
                   dedekind::morphologies::ModularCongruence<N>> = true;
template <auto N>
inline constexpr bool
    is_transitive_v<typename dedekind::morphologies::Modular<N>::machine_type,
                    dedekind::morphologies::ModularCongruence<N>> = true;

// The native machine op preserves ≡ mod N only when N | 2^w --- i.e.\ when N
// is a power of two.  The carrier is unsigned = ℤ/2^w, whose congruence
// quotients are exactly the ℤ/2^k; for N ∤ 2^w (e.g.\ 12) native wrapping
// breaks the congruence at the 2^w boundary (UINT_MAX + 1 wraps to 0, not to
// its mod-N successor).  The carrier must also be @b unsigned so that
// wraparound is @b defined: signed @c int has undefined-behaviour overflow, so
// @c std::plus<int> is not a total @c V×V→V operation (Copilot #803).  Gating
// on @c std::unsigned_integral @b and @c std::has_single_bit keeps the trait
// SOUND: the claim is withheld for signed or non-power-of-two N rather than
// falsely certified (those moduli quotient abstract ℤ, not the machine
// carrier).
template <auto N>
  requires(std::unsigned_integral<decltype(N)> &&
           std::has_single_bit(
               static_cast<std::make_unsigned_t<decltype(N)>>(N)))
inline constexpr bool is_congruence_v<
    dedekind::morphologies::ModularCongruence<N>,
    typename dedekind::morphologies::Modular<N>::machine_type,
    std::plus<typename dedekind::morphologies::Modular<N>::machine_type>> =
    true;
template <auto N>
  requires(std::unsigned_integral<decltype(N)> &&
           std::has_single_bit(
               static_cast<std::make_unsigned_t<decltype(N)>>(N)))
inline constexpr bool is_congruence_v<
    dedekind::morphologies::ModularCongruence<N>,
    typename dedekind::morphologies::Modular<N>::machine_type,
    std::multiplies<
        typename dedekind::morphologies::Modular<N>::machine_type>> = true;

template <auto N>
struct quotient_congruence<dedekind::morphologies::Modular<N>> {
  using type = dedekind::morphologies::ModularCongruence<N>;
  using carrier = typename dedekind::morphologies::Modular<N>::machine_type;
};

// Witnesses at a power-of-two modulus (8 | 2^w), where native wrapping DOES
// preserve the congruence: the mod-8 relation is an equivalence, a congruence
// for +, and Modular<8> = unsigned/(≡ mod 8) is the genuine (non-trivial) H-leg
// congruence quotient --- witnessed by a relation, not a bare type pointer.
static_assert(
    IsEquivalence<unsigned, dedekind::morphologies::ModularCongruence<8u>>,
    "x ≡ y (mod 8) is reflexive, symmetric, transitive.");
static_assert(IsCongruence<dedekind::morphologies::ModularCongruence<8u>,
                           unsigned, std::plus<unsigned>>,
              "x ≡ y (mod 8) is preserved by native + (8 | 2^w): a genuine "
              "congruence.");
static_assert(
    IsCongruenceQuotient<dedekind::morphologies::Modular<8u>,
                         std::plus<unsigned>>,
    "Modular<8> = unsigned/(≡ mod 8): the machine-native H-leg congruence "
    "quotient (8 is a power of two).");
// And the honest negative: Modular<12> is NOT a congruence quotient of the
// machine carrier (12 ∤ 2^w), so the native-op reading is correctly withheld.
static_assert(
    !IsCongruenceQuotient<dedekind::morphologies::Modular<12u>,
                          std::plus<unsigned>>,
    "Modular<12> is NOT a machine congruence quotient: native + wraps at 2^w, "
    "which does not preserve ≡ mod 12 (12 ∤ 2^w).");

}  // namespace dedekind::category

namespace dedekind::morphologies {

/** @section cyclic__Formal_Verification — main-source witnesses
 *
 *  These @c static_assert s travel with the carrier definitions so
 *  downstream modules see them immediately on import.  Tests in
 *  @c morphologies/modular_test.cpp duplicate the runtime / probe
 *  coverage but the structural claims live here.
 */

// Modular<N> as a finite cyclic ring Z/NZ.
static_assert(dedekind::category::IsRing<Modular<256>, std::plus<Modular<256>>,
                                         std::multiplies<Modular<256>>>,
              "Modular<256> must satisfy category::IsRing (Z/256Z).");

static_assert(
    dedekind::category::IsCommutativeRing<Modular<256>, std::plus<Modular<256>>,
                                          std::multiplies<Modular<256>>>,
    "Modular<256> must satisfy category::IsCommutativeRing.");

static_assert(
    dedekind::category::IsCyclicGroup<Modular<256>, std::plus<Modular<256>>>,
    "Modular<256> under + is the archetypal cyclic group Z/256Z.");

static_assert(
    dedekind::category::cyclic_order_v<Modular<256>, std::plus<Modular<256>>> ==
        256,
    "Modular<256>'s cyclic-group order is 256.");

// Modular<N> also satisfies the operational `morphologies::IsCyclic`
// shape concept via its `Domain` / `generator()` / `successor()`
// member API --- the canonical bridge between the operational and
// axiomatic cyclic concepts.
static_assert(IsCyclic<Modular<256>>,
              "Modular<256> exposes the morphologies::IsCyclic shape "
              "(Domain / generator() / successor()).");

// Peano-coherence witness for #388: the carrier-level
// `T::successor(x)` member API and the abstract Peano successor
// `S(x) = x + 1` agree on Modular<N>.  This pins the
// "operational successor == algebraic successor" claim made in
// the morphologies:archimedean Vocabulary_Notes block at the
// type level — without it, a future edit to Modular<N> could
// silently drift the two views apart.
static_assert(Modular<256>::successor(Modular<256>{42}) ==
                  (Modular<256>{42} + Modular<256>{1}),
              "Modular<N>::successor(x) must equal the Peano successor "
              "S(x) = x + 1 (member-API ↔ algebraic-axiom coherence).");
static_assert(Modular<256>::generator() == Modular<256>{1},
              "Modular<N>::generator() must be the multiplicative "
              "identity 1 — it is what S iterates to enumerate Z/NZ.");

// CyclicRing<T, N>: the experimental int-backed sibling.  Exercises
// the same operational shape concept on a carrier that does not
// otherwise plug into the categorical trait machinery.
static_assert(IsCyclic<CyclicRing<int, 100>>,
              "CyclicRing<int, 100> satisfies morphologies::IsCyclic.");
static_assert(IsCyclicRing<CyclicRing<int, 100>>,
              "CyclicRing<int, 100> satisfies morphologies::IsCyclicRing "
              "(IsCyclic + ring-shaped + and *).");

// ===========================================================================
// First Isomorphism Theorem — first concrete instance (#718 Slice 4).
//
// The reusable typed surface lives in @c :category::image:
//   - opt-in @c kernel_quotient<F>::Class trait family,
//   - opt-in @c image_carrier<F>::type trait family,
//   - @c WitnessesFirstIso<F, Connector> concept gating a user-supplied
//     iso against the trait registry.
//
// Per-instance work is the short pattern:
//
//   1. Define the homomorphism @c F as an @c IsArrow.
//   2. Hand-roll an iso connector @c A/ker(F) @c → @c im(F).
//   3. Register the two textbook claims:
//        @c kernel_quotient<F>::Class @c = @c A/ker(F),
//        @c image_carrier<F>::type   @c = @c im(F).
//   4. @c static_assert(WitnessesFirstIso<F, Connector>).
//
// Below: the @c mod_2: @c int @c → @c bool instance.  Same pattern
// works for @c mod_n, parity-on-@c ℕ, any concrete homomorphism a
// later slice instantiates.  Textbook anchor: Burris-Sankappanavar
// §II.6, Birkhoff & Mac Lane "Algebra" §III.
//
// At mod_2 the textbook claim is:
//
//   @c int/ker(mod_2)   ≅   @c im(mod_2)
//   @c ──────────────       ───────────
//        Modular<2>            bool        (mod_2 is surjective)
//
// recovering @c bool ≅ ℤ/2ℤ as the categorical iso predicted by the
// First-Iso theorem (the algebraic side, @c bool ≡ 𝔽₂, is already
// established in #400).
// ===========================================================================

namespace first_iso_mod_2 {

/** @brief The parity homomorphism @c mod_2: @c int @c → @c bool.
 *
 *  @details Uses @c x @c % @c 2 rather than @c x @c & @c 1: the
 *  representation-independent parity test matches the textbook
 *  reading "remainder mod 2" exactly, and is well-defined for
 *  negative @c x on every C++ implementation (the tests exercise
 *  negative inputs). */
export struct mod_2_arrow {
  using Domain = int;
  using Codomain = bool;
  constexpr bool operator()(int x) const noexcept { return x % 2 != 0; }
};

/** @brief Hand-rolled iso connector @c Modular<2> @c → @c bool.
 *
 *  @details Sends the residue class @c [0] (the "even" class) to
 *  @c false and @c [1] (the "odd" class) to @c true.  Gated below
 *  by @c WitnessesFirstIso against the textbook trait claims —
 *  if the Domain or Codomain drift, the static_assert fails. */
export struct connector {
  using Domain = dedekind::morphologies::Modular<2>;
  using Codomain = bool;
  constexpr bool operator()(Domain m) const noexcept { return m.value != 0; }
};

/** @brief Inverse direction: @c bool @c → @c Modular<2>. */
export struct connector_inv {
  using Domain = bool;
  using Codomain = dedekind::morphologies::Modular<2>;
  constexpr Codomain operator()(bool b) const noexcept {
    return Codomain(b ? 1 : 0);
  }
};

/** @brief Free-function @c inverse hook satisfying
 *         @c :morphism::IsIsomorphism. */
export constexpr connector_inv inverse(connector) noexcept { return {}; }
export constexpr connector inverse(connector_inv) noexcept { return {}; }

}  // namespace first_iso_mod_2

}  // namespace dedekind::morphologies

namespace dedekind::category {

// Textbook claim 1: @c int/ker(mod_2) IS @c Modular<2> (the quotient
// of @c int by parity-congruence inhabits the cyclic-ring carrier).
template <>
struct kernel_quotient<dedekind::morphologies::first_iso_mod_2::mod_2_arrow> {
  using Class = dedekind::morphologies::Modular<2>;
};

// Textbook claim 2: @c im(mod_2) IS @c bool (mod_2 is surjective
// onto the Boolean carrier).
template <>
struct image_carrier<dedekind::morphologies::first_iso_mod_2::mod_2_arrow> {
  using type = bool;
};

// THE crown — typed witness of the First Isomorphism Theorem at
// the parity-homomorphism instance.  The static_assert mechanically
// type-checks three pieces:
//
//   (i)   the connector is an iso (IsIsomorphism<connector>);
//   (ii)  the connector's Domain matches kernel_quotient<F>::Class
//         (= Modular<2>);
//   (iii) the connector's Codomain matches image_carrier<F>::type
//         (= bool).
//
// A regression in any leg surfaces here at compile time.  In
// particular, hand-rolling an iso between unrelated types and
// labelling it "First-Iso witness" no longer suffices — the
// trait registry must agree.
static_assert(
    WitnessesFirstIso<dedekind::morphologies::first_iso_mod_2::mod_2_arrow,
                      dedekind::morphologies::first_iso_mod_2::connector>,
    "First-Isomorphism-Theorem at mod_2 (Burris-Sankappanavar §II.6): "
    "the connector's typed shape matches the textbook claim that "
    "int/ker(mod_2) is Modular<2> and im(mod_2) is bool.");

}  // namespace dedekind::category

// (The original @c dedekind::morphologies block was already closed
// above where we crossed into @c dedekind::category for the First-Iso
// trait registrations.  No reopening needed; this file ends after
// the static_assert.)

namespace dedekind::morphologies {
/** @brief The largest prime field of a machine word: @f$\mathbb{F}_p@f$ with
 *  @f$p = 2^{64} - 59@f$, the largest prime below @f$2^{64}@f$.  The field
 *  beside the ring @c std::uint64_t @f$= \mathbb{Z}/2^{64}@f$. */
export using 𝔽ₚ = Modular<18446744073709551557ull>;
/** @brief @c GF_p --- the universe over the field, @c 𝔸<𝔽ₚ>{}: the twin of
 *  Python's @c GF_p (@c A(𝔽ₚ)), named for the Galois field GF(p). */
export inline constexpr auto GF_p =
    dedekind::sets::𝔸<𝔽ₚ, dedekind::category::Boole, dedekind::sets::Finite>{};

static_assert(
    is_prime(2) && is_prime(7) && !is_prime(1) && !is_prime(6) &&
        is_prime(2305843009213693951ull) &&
        !is_prime(18446744073709551615ull) && is_prime(𝔽ₚ::modulus),
    "2, 7, 2^61 - 1 and 2^64 - 59 are prime; 1, 6, 2^64 - 1 are not.");
static_assert(dedekind::category::IsTotal<Modular<7u>, std::minus<Modular<7u>>>,
              "subtraction is total on ℤ/N: the group inverse of +.");
static_assert(
    dedekind::category::IsField<Modular<7u>, std::plus<Modular<7u>>,
                                std::multiplies<Modular<7u>>> &&
        dedekind::category::IsField<𝔽ₚ, std::plus<𝔽ₚ>, std::multiplies<𝔽ₚ>>,
    "ℤ/p is a field for prime p.");
static_assert(!dedekind::category::IsField<Modular<6u>, std::plus<Modular<6u>>,
                                           std::multiplies<Modular<6u>>> &&
                  !std::invocable<std::divides<>, Modular<6u>, Modular<6u>>,
              "ℤ/6 is a ring, not a field: it has no division.");
static_assert(𝔽ₚ{𝔽ₚ::modulus - 1} * 𝔽ₚ{𝔽ₚ::modulus - 1} == 𝔽ₚ{1} &&
                  𝔽ₚ{1} / 𝔽ₚ{3} * 𝔽ₚ{3} == 𝔽ₚ{1},
              "in 𝔽ₚ, (-1)² = 1 and 3 · 3⁻¹ = 1, through 128 bits.");
}  // namespace dedekind::morphologies
