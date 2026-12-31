import Jlt.Instances

/-!
# One result type: clause 2b at the level of types

`T_Call` and `T_Use` type a call `f(ē)` annotated `ts` by any function or
template of name `f` whose parameter types (at some `σ̄`) are `ts`, at that
definition's result type.  `Coherent` (clause 2b, `Jlt.Instances`) asks that
two such definitions give the same value; nothing asks that they give the
same type.  This module states that hypothesis (`OneType`) and shows:

* `Listings.twoMk_two_types`: an ok program with two templates `mk` of equal
  parameter types, returning the structs `P` and `Q` of equal fields, in
  which one closed call is typed at `P` and at `Q`.  The program meets
  `Unique3` and `Coherent` (both bodies give the tuple `{0u}`), and fails
  `OneType`: `Coherent` does not imply `OneType`.
* `typed_unique`: under `Unique3` and `OneType`, at no constraint (`Δ = []`),
  an expression has at most one type.
* `Listings.reqs_two_types`: under a constraint, T-Req alone gives one
  expression two types, whatever the declarations.
* `Listings.oneType3`, `Listings.oneType4`: Listings 3 and 4 meet `OneType`.
-/

set_option autoImplicit false

namespace Jlt.Featherweight

variable {S : Atoms}

/-- A definition of `f` accepts the argument types `ts` and gives the result
type `τ`: a function whose parameter types are `ts` and whose result type is
`τ`, or a template at some `σ̄` (as many as its parameters) whose parameter
types are `ts` and whose result type is `τ` there.  As `Picks`, by the
declarations; the constraints are not asked. -/
def Returns (P : List (Decl S)) (f : Name) (ts : List (Ty S)) (τ : Ty S) : Prop :=
  (∃ (ps : List (Param S)) (B : Body S), Decl.func none τ f ps B ∈ P ∧ ts = ps.map Param.ty) ∨
  (∃ (αs : List Name) (Qs : List (Constr S)) (τ₀ : Ty S) (ps : List (Param S)) (B : Body S)
      (σs : List (Ty S)),
    Decl.func (some ⟨αs, Qs⟩) τ₀ f ps B ∈ P ∧ σs.length = αs.length ∧
    ts = ps.map (fun p => p.ty.subst (TSubst.mk αs σs)) ∧ τ = τ₀.subst (TSubst.mk αs σs))

/-- Clause 2b in translation: where two definitions of a name accept the same
argument types, they give the same result type (Table `tab:kernel-conditions`). -/
def OneType (P : List (Decl S)) : Prop :=
  ∀ {f : Name} {ts : List (Ty S)} {τ₁ τ₂ : Ty S}, Returns P f ts τ₁ → Returns P f ts τ₂ → τ₁ = τ₂

theorem Returns.mono {P Q : List (Decl S)} (hs : ∀ d, d ∈ P → d ∈ Q) {f : Name}
    {ts : List (Ty S)} {τ : Ty S} : Returns P f ts τ → Returns Q f ts τ
  | .inl ⟨ps, B, hm, h⟩ => .inl ⟨ps, B, hs _ hm, h⟩
  | .inr ⟨αs, Qs, τ₀, ps, B, σs, hm, h⟩ => .inr ⟨αs, Qs, τ₀, ps, B, σs, hs _ hm, h⟩

theorem OneType.mono {P Q : List (Decl S)} (hs : ∀ d, d ∈ P → d ∈ Q) (hO : OneType Q) :
    OneType P := fun h1 h2 => hO (h1.mono hs) (h2.mono hs)

/-- A call typed by T-Call or T-Use is typed at a type its definition
returns. -/
theorem typed_call_returns {P : List (Decl S)} {Γ : Ctx S} {f : Name} {ts : List (Ty S)}
    {es : List (Expr S)} {τ : Ty S} (h : Typed P [] Γ (.call f ts es) τ) : Returns P f ts τ := by
  cases h with
  | T_Call hm hts _ => exact .inl ⟨_, _, hm, hts⟩
  | T_Use hm hl _ hts _ hτ => exact .inr ⟨_, _, _, _, _, _, hm, hl, hts, hτ⟩
  | T_Req hn => exact (names_nil' hn).elim
  | T_Conv hn => exact (names_nil' hn).elim

/-- A derivation by T-Req or T-Conv at no constraint is impossible. -/
local macro "noreq" : tactic => `(tactic| (exfalso; apply names_nil'; assumption))

/-- **Uniqueness of types**, at no constraint: under `Unique3` (one struct of
each name, for `T_ObjCall`, `T_ObjUse`, `T_Mem`, `T_MemUse`) and `OneType`
(for `T_Call`, `T_Use`), an expression has at most one type. -/
theorem typed_unique {P : List (Decl S)} (hU : Unique3 P) (hO : OneType P) {Γ : Ctx S} :
    ∀ (e : Expr S) {τ τ' : Ty S}, Typed P [] Γ e τ → Typed P [] Γ e τ' → τ = τ'
  | .var _, _, _, h1, h2 => by
    cases h1 with
    | T_Var l1 =>
      cases h2 with
      | T_Var l2 => rw [l1] at l2; exact Option.some.inj l2
      | _ => noreq
    | _ => noreq
  | .const _, _, _, h1, h2 => by
    cases h1 with
    | T_Const c1 =>
      cases h2 with
      | T_Const c2 => subst c1 c2; rfl
      | _ => noreq
    | _ => noreq
  | .un _ e, _, _, h1, h2 => by
    cases h1 with
    | T_Un u1 e1 =>
      cases h2 with
      | T_Un u2 e2 =>
        cases typed_unique hU hO e e1 e2
        rw [u1] at u2; cases u2; rfl
      | _ => noreq
    | _ => noreq
  | .bin _ a b, _, _, h1, h2 => by
    cases h1 with
    | T_Op o1 a1 b1 =>
      cases h2 with
      | T_Op o2 a2 b2 =>
        cases typed_unique hU hO a a1 a2
        cases typed_unique hU hO b b1 b2
        rw [o1] at o2; cases o2; rfl
      | _ => noreq
    | _ => noreq
  | .pbin _ a b, _, _, h1, h2 => by
    cases h1 with
    | T_POp o1 a1 b1 =>
      cases h2 with
      | T_POp o2 a2 b2 =>
        cases typed_unique hU hO a a1 a2
        cases typed_unique hU hO b b1 b2
        rw [o1] at o2; cases o2; rfl
      | _ => noreq
    | _ => noreq
  | .cond _ a _, _, _, h1, h2 => by
    cases h1 with
    | T_Choice _ a1 _ =>
      cases h2 with
      | T_Choice _ a2 _ => exact typed_unique hU hO a a1 a2
      | _ => noreq
    | _ => noreq
  | .call _ _ _, _, _, h1, h2 => hO (typed_call_returns h1) (typed_call_returns h2)
  | .ocall _ _ _, _, _, h1, h2 => by
    cases h1 with
    | T_ObjCall _ m1 _ =>
      cases h2 with
      | T_ObjCall _ m2 _ =>
        obtain ⟨-, -, c⟩ := hU.struct m1 m2
        cases c; rfl
      | _ => noreq
    | T_ObjUse _ m1 _ _ _ t1 =>
      cases h2 with
      | T_ObjUse _ m2 _ _ _ t2 =>
        obtain ⟨hh, -, c⟩ := hU.struct m1 m2
        cases hh; cases c; subst t1 t2; rfl
      | _ => noreq
    | _ => noreq
  | .agg _ _, _, _, h1, h2 => by
    cases h1 with
    | T_Agg => cases h2 with
      | T_Agg => rfl
      | _ => noreq
    | T_AggUse => cases h2 with
      | T_AggUse => rfl
      | _ => noreq
    | _ => noreq
  | .mem _ _ _, _, _, h1, h2 => by
    cases h1 with
    | T_Mem _ m1 f1 =>
      cases h2 with
      | T_Mem _ m2 f2 =>
        obtain ⟨-, rfl, -⟩ := hU.struct m1 m2
        rw [f1] at f2; exact Option.some.inj f2
      | _ => noreq
    | T_MemUse _ m1 _ f1 t1 =>
      cases h2 with
      | T_MemUse _ m2 _ f2 t2 =>
        obtain ⟨hh, rfl, -⟩ := hU.struct m1 m2
        cases hh
        rw [f1] at f2; cases f2; subst t1 t2; rfl
      | _ => noreq
    | _ => noreq
  | .cast _ _, _, _, h1, h2 => by
    cases h1 with
    | T_Cast => cases h2 with
      | T_Cast => rfl
      | _ => noreq
    | _ => noreq
  | .cid _ _ _, _, _, h1, h2 => by
    cases h1 with
    | T_Cid => cases h2 with
      | T_Cid => rfl
      | _ => noreq
    | _ => noreq

namespace Listings
open Four

/-! ## The witness: two templates `mk`, one call, two types

```
struct P { unsigned a; };
struct Q { unsigned a; };
template <typename T> constexpr P mk(T x) { return P{0u}; }
template <typename T> constexpr Q mk(T x) { return Q{0u}; }
```
C++ lets both templates be declared: function templates that differ in their
return type are distinct, and so are their instances ([defns.signature.templ],
[temp.over.link]/2); a call `mk(1u)` is ambiguous
([over.match.best.general]/3). -/

def twoPD : Decl S4 := .struct none "P" [(tUint, "a")] none
def twoQD : Decl S4 := .struct none "Q" [(tUint, "a")] none
def mkPD : Decl S4 :=
  .func (some ⟨["T"], []⟩) (.str "P") "mk" [val (tv "T") "x"] (.ret (.agg (.str "P") [u32 0]))
def mkQD : Decl S4 :=
  .func (some ⟨["T"], []⟩) (.str "Q") "mk" [val (tv "T") "x"] (.ret (.agg (.str "Q") [u32 0]))

abbrev twoDecls : List (Decl S4) := [twoPD, twoQD, mkPD, mkQD]
abbrev twoProg : Program S4 := ⟨[.decl twoPD, .decl twoQD, .decl mkPD, .decl mkQD]⟩

/-- `mk(1u)`, annotated with the parameter type at `T := unsigned`. -/
abbrev mkCall : Expr S4 := .call "mk" [tUint] [u32 1]

theorem twoProg_ok : twoProg.ok := by
  items
  · ft
  · ft
  · ft
  · ft

theorem twoMk_unique : Unique3 twoDecls := by
  constructor
  · intro h h' O fs fs' c c' h1 h2
    simp [twoPD, twoQD, mkPD, mkQD] at h1 h2
    rcases h1 with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ <;>
      rcases h2 with ⟨rfl, h2, rfl, rfl⟩ | ⟨rfl, h2, rfl, rfl⟩ <;>
      first | exact ⟨rfl, rfl, rfl⟩ | simp_all
  · intro αs αs' C Qs Qs' h1 h2
    simp [twoPD, twoQD, mkPD, mkQD] at h1

/-- A call of `mk` reaches an instance of one of the two templates, whose
body is an aggregate of `0u`. -/
theorem twoMk_picks {f : Name} {ts : List (Ty S4)} {ps : List (Param S4)} {B : Body S4}
    (hp : Picks twoDecls f ts ps B) : ∃ O, B = .ret (.agg (.str O) [u32 0]) := by
  rcases hp with ⟨τ, hm, _⟩ | ⟨h, τ₀, ps₀, B₀, σs, τ, hm, hi, _⟩
  · simp [twoPD, twoQD, mkPD, mkQD] at hm
  · simp [twoPD, twoQD, mkPD, mkQD] at hm
    rcases hm with ⟨rfl, rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl, rfl⟩ <;>
    · simp only [Decl.inst] at hi
      split at hi
      · simp only [Decl.subst, Option.some.injEq, Decl.func.injEq] at hi
        obtain ⟨-, -, -, -, rfl⟩ := hi
        exact ⟨_, rfl⟩
      · exact nomatch hi

/-- Either body gives the tuple `{0u}`. -/
theorem twoMk_body {η : Env S4} {O : Name} {v : Value S4}
    (h : EBody twoDecls η (.ret (.agg (.str O) [u32 0])) v) :
    v = .tuple [.atom (.uint (BitVec.ofNat 32 0))] := by
  cases h with
  | E_Return he =>
    cases he with
    | E_Agg ha =>
      cases ha with
      | cons h0 hn =>
        cases hn
        cases h0
        rfl

/-- **Clause 2b holds**: the two templates give the same value. -/
theorem twoMk_coherent : Coherent twoDecls := by
  intro f ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ hp₁ hp₂ _ _ hb₁ hb₂
  obtain ⟨O₁, rfl⟩ := twoMk_picks hp₁
  obtain ⟨O₂, rfl⟩ := twoMk_picks hp₂
  rw [twoMk_body hb₁, twoMk_body hb₂]

theorem mkCall_P : Typed twoDecls [] [] mkCall (.str "P") :=
  Typed.T_Use (τ := .str "P") (ps := [val (tv "T") "x"]) (B := .ret (.agg (.str "P") [u32 0]))
    (σs := [tUint]) (List.Mem.tail _ (List.Mem.tail _ (List.Mem.head _))) rfl .nil
    (by simp [Ty.subst, TSubst.mk, List.lookup]) (.cons (.T_Const rfl) .nil) rfl

theorem mkCall_Q : Typed twoDecls [] [] mkCall (.str "Q") :=
  Typed.T_Use (τ := .str "Q") (ps := [val (tv "T") "x"]) (B := .ret (.agg (.str "Q") [u32 0]))
    (σs := [tUint]) (List.Mem.tail _ (List.Mem.tail _ (List.Mem.tail _ (List.Mem.head _)))) rfl
    .nil (by simp [Ty.subst, TSubst.mk, List.lookup]) (.cons (.T_Const rfl) .nil) rfl

/-- **The hypothesis is needed.**  The program is ok, declares no struct
twice and meets clause 2b on values (`Coherent`), and the closed call
`mk(1u)` is typed at `P` and at `Q`, which differ: it fails `OneType`, so
`Coherent` does not imply `OneType`. -/
theorem twoMk_two_types :
    twoProg.ok ∧ Unique3 twoDecls ∧ Coherent twoDecls ∧
      Typed twoDecls [] [] mkCall (.str "P") ∧ Typed twoDecls [] [] mkCall (.str "Q") ∧
      (.str "P" : Ty S4) ≠ .str "Q" ∧ ¬ OneType twoDecls :=
  ⟨twoProg_ok, twoMk_unique, twoMk_coherent, mkCall_P, mkCall_Q, by simp,
    fun hO => absurd (hO (typed_call_returns mkCall_P) (typed_call_returns mkCall_Q)) (by simp)⟩

/-! ## Under a constraint

At `Δ ≠ []`, T-Req types an expression at the type a required expression
states, and two requirements named by `Δ` may state two types for one
expression.  No hypothesis on the declarations excludes it: the
declarations below are empty. -/

/-- `requires (T a) { { ~a } -> same_as<T>; { ~a } -> same_as<U>; }` -/
def twoReq : Constr S4 :=
  .requires [val (tv "T") "a"]
    [⟨.un .compl (var "a"), .sameAs, tv "T"⟩, ⟨.un .compl (var "a"), .sameAs, tv "U"⟩]

/-- `~x`, with `x : T`, is typed at `T` and at `U` under `twoReq`, among no
declarations, which meet `Unique3` and `OneType`. -/
theorem reqs_two_types :
    Unique3 ([] : List (Decl S4)) ∧ OneType ([] : List (Decl S4)) ∧
      Typed [] [twoReq] [("x", tv "T")] (.un .compl (var "x")) (tv "T") ∧
      Typed [] [twoReq] [("x", tv "T")] (.un .compl (var "x")) (tv "U") ∧
      (tv "T" : Ty S4) ≠ tv "U" := by
  refine ⟨⟨fun h => (nomatch h), fun h => (nomatch h)⟩, ?_, ?_, ?_, by simp⟩
  · intro f ts τ₁ τ₂ h1 _
    rcases h1 with ⟨_, _, h, _⟩ | ⟨_, _, _, _, _, _, h, _⟩ <;> exact nomatch h
  · exact Typed.T_Req (ps := [val (tv "T") "a"]) (es := [var "x"]) (Names.here (List.Mem.head _))
      (List.Mem.head _) (.cons (.T_Var rfl) .nil) rfl
  · exact Typed.T_Req (ps := [val (tv "T") "a"]) (es := [var "x"]) (Names.here (List.Mem.head _))
      (List.Mem.tail _ (List.Mem.head _)) (.cons (.T_Var rfl) .nil) rfl

/-! ## Listings 3 and 4 -/

/-- The result types in the declarations of Listing 4: the literal operator
gives `byte`, `gcd` gives `unsigned`, the overload `times` gives `byte` at
`bit_not<byte>, byte, size_t`, and the template `times` at `F, T` gives `T`. -/
theorem returns4 {f : Name} {ts : List (Ty S4)} {τ : Ty S4} (h : Returns decls4 f ts τ) :
    (f = "operator\"\"_b" ∧ τ = tByte) ∨ (f = "gcd" ∧ τ = tUint) ∨
    (f = "times" ∧ ts = [tBitNot, tByte, tSize] ∧ τ = tByte) ∨
    (∃ F T, f = "times" ∧ ts = [F, T, tSize] ∧ τ = T) := by
  rcases h with ⟨ps, B, hm, hts⟩ | ⟨αs, Qs, τ₀, ps, B, σs, hm, hl, hts, hτ⟩
  · simp [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, euclidD,
      gcdD, timesOverD] at hm
    rcases hm with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩
    · exact .inl ⟨rfl, rfl⟩
    · exact .inr (.inl ⟨rfl, rfl⟩)
    · exact .inr (.inr (.inl ⟨rfl, hts, rfl⟩))
  · simp [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, euclidD,
      gcdD, timesOverD] at hm
    obtain ⟨⟨rfl, rfl⟩, rfl, rfl, rfl, rfl⟩ := hm
    match σs, hl with
    | [F, T], _ =>
      refine .inr (.inr (.inr ⟨F, T, rfl, ?_, ?_⟩))
      · subst hts; simp [Ty.subst, TSubst.mk, List.lookup]
      · subst hτ; rfl

/-- **`OneType` for Listing 4.**  The overload `times` and the template
`times` at `bit_not<byte>, byte` both give `byte`. -/
theorem oneType4 : OneType decls4 := by
  intro f ts τ₁ τ₂ h1 h2
  rcases returns4 h1 with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ | ⟨F, T, rfl, rfl, rfl⟩ <;>
    rcases returns4 h2 with ⟨he, rfl⟩ | ⟨he, rfl⟩ | ⟨he, hts, rfl⟩ | ⟨F', T', he, hts, rfl⟩
  all_goals first
    | rfl
    | exact absurd he (by decide)
    | (simp only [List.cons.injEq, and_true] at hts
       obtain ⟨rfl, rfl⟩ := hts
       rfl)

theorem oneType3 : OneType decls3 :=
  oneType4.mono (fun _ h => List.mem_append_left _ h)

end Listings

end Jlt.Featherweight
