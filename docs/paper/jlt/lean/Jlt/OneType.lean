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
* `typed_unique'`: under a constraint whose requirements have the shape of
  clause 2a (`Shaped`) and give one type to one expression (`OneReq`), an
  expression has at most one type.  `Listings.not_oneReq_twoReq`: the
  constraint of `reqs_two_types` fails `OneReq`.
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

/-! # One result type under a constraint

A requirement is a declaration of the archetype.  `OneReq` asks of the
requirements that `Δ` names what `OneType` asks of the definitions: where two
requirements, or a requirement and another rule, give a type to the same
expression, the types are equal.  With the shape of clause 2a (`Shaped`, the
conditions `QOK` asks of a `requires`) it gives `typed_unique'`: under
`Unique3`, `OneType`, `Shaped` and `OneReq`, at any `Δ`, an expression has at
most one type. -/

namespace Jlt.Featherweight

variable {S : Atoms}

/-- The immediate subexpressions of an expression. -/
def Expr.args : Expr S → List (Expr S)
  | .var _ => []
  | .const _ => []
  | .un _ a => [a]
  | .bin _ a b => [a, b]
  | .pbin _ a b => [a, b]
  | .cond c a b => [c, a, b]
  | .call _ _ es => es
  | .ocall _ e es => e :: es
  | .agg _ es => es
  | .mem _ e _ => [e]
  | .cast _ e => [e]
  | .cid _ _ _ => []

theorem Expr.sizeOf_arg {a e : Expr S} (h : a ∈ e.args) : sizeOf a < sizeOf e := by
  cases e <;> simp only [Expr.args, List.mem_cons, List.not_mem_nil, or_false] at h
  all_goals first
    | (rcases h with rfl | rfl | rfl <;> simp <;> omega)
    | (rcases h with rfl | h
       · simp; omega
       · have := List.sizeOf_lt_of_mem h; simp; omega)
    | (have := List.sizeOf_lt_of_mem h; simp; omega)

/-- `ObjReturns P σ ts τ`: the call operator of the struct (or struct template
instance) `σ` accepts the argument types `ts` and gives `τ`; as `Returns`,
for `T_ObjCall` and `T_ObjUse`. -/
def ObjReturns (P : List (Decl S)) (σ : Ty S) (ts : List (Ty S)) (τ : Ty S) : Prop :=
  (∃ (O : Name) (fs : List (Ty S × Name)) (ps : List (Param S)) (B : Body S),
    σ = .str O ∧ Decl.struct none O fs (some ⟨τ, ps, B⟩) ∈ P ∧ ts = ps.map Param.ty) ∨
  (∃ (O : Name) (σs : List (Ty S)) (αs : List Name) (Qs : List (Constr S))
      (fs : List (Ty S × Name)) (τ₀ : Ty S) (ps : List (Param S)) (B : Body S),
    σ = .app O σs ∧ Decl.struct (some ⟨αs, Qs⟩) O fs (some ⟨τ₀, ps, B⟩) ∈ P ∧
    σs.length = αs.length ∧ ts = ps.map (fun p => p.ty.subst (TSubst.mk αs σs)) ∧
    τ = τ₀.subst (TSubst.mk αs σs))

/-- Clause 2a at what `Δ` names: each `requires` that `Δ` names has
parameters of distinct names and required expressions of the shape
`ReqShape`, as `QOK` asks of a `requires` in a header or a concept. -/
def Shaped (P : List (Decl S)) (Δ : List (Constr S)) : Prop :=
  ∀ {ps : List (Param S)} {rs : List (Req S)}, Names P Δ (.requires ps rs) →
    (ps.map Param.name).Nodup ∧ ∀ r ∈ rs, ReqShape ps r.expr

/-- **One result type for requirements**: where two `same_as` requirements
named by `Δ`, or such a requirement and a rule for the operator, function or
call operator it applies, accept the same argument types, they give the same
result type.  Syntactic: no field mentions `Typed`.

* `req`: two requirements over parameters of the same types whose expressions,
  with the same arguments put for the parameters, are the same expression;
* `un`, `bin`: a required operator at atoms where `S.unTy` / `S.binTy` give a
  type (`ReqShape` has no `⊘`);
* `call`: a required call `f` annotated `ts` where a definition of `f`
  accepts `ts` (`Returns`, for `T_Call` and `T_Use`);
* `obj`: a required call of an object of type `σ` with further arguments of
  types `ts`, where the call operator of `σ` accepts `ts` (`ObjReturns`).

`convertible_to` requirements need nothing: `T_Conv` types a cast, at its
annotation, as `T_Cast` does. -/
structure OneReq (P : List (Decl S)) (Δ : List (Constr S)) : Prop where
  req : ∀ {ps ps' : List (Param S)} {rs rs' : List (Req S)} {r r' : Expr S} {τ τ' : Ty S},
    Names P Δ (.requires ps rs) → (⟨r, .sameAs, τ⟩ : Req S) ∈ rs →
    Names P Δ (.requires ps' rs') → (⟨r', .sameAs, τ'⟩ : Req S) ∈ rs' →
    ps.map Param.ty = ps'.map Param.ty → ∀ es : List (Expr S), es.length = ps.length →
    r.substVars ((ps.map Param.name).zip es) = r'.substVars ((ps'.map Param.name).zip es) →
    τ = τ'
  un : ∀ {ps : List (Param S)} {rs : List (Req S)} {u : S.USym} {a : Name} {τ : Ty S} {b₁ b : S.A},
    Names P Δ (.requires ps rs) → (⟨.un u (.var a), .sameAs, τ⟩ : Req S) ∈ rs →
    ps.map Param.ty = [.atom b₁] → S.unTy u b₁ = some b → τ = .atom b
  bin : ∀ {ps : List (Param S)} {rs : List (Req S)} {o : S.BSym} {a a' : Name} {τ : Ty S}
      {b₁ b₂ b : S.A},
    Names P Δ (.requires ps rs) → (⟨.bin o (.var a) (.var a'), .sameAs, τ⟩ : Req S) ∈ rs →
    ps.map Param.ty = [.atom b₁, .atom b₂] → S.binTy o b₁ b₂ = some b → τ = .atom b
  call : ∀ {ps : List (Param S)} {rs : List (Req S)} {f : Name} {ts : List (Ty S)}
      {es : List (Expr S)} {τ τ' : Ty S},
    Names P Δ (.requires ps rs) → (⟨.call f ts es, .sameAs, τ⟩ : Req S) ∈ rs →
    Returns P f ts τ' → τ = τ'
  obj : ∀ {ps : List (Param S)} {rs : List (Req S)} {σ : Ty S} {a : Name} {es : List (Expr S)}
      {τ τ' : Ty S} {ts : List (Ty S)},
    Names P Δ (.requires ps rs) → (⟨.ocall σ (.var a) es, .sameAs, τ⟩ : Req S) ∈ rs →
    ps.map Param.ty = σ :: ts → ObjReturns P σ ts τ' → τ = τ'

theorem shaped_nil {P : List (Decl S)} : Shaped P [] := fun hn => (names_nil' hn).elim

theorem oneReq_nil {P : List (Decl S)} : OneReq P [] where
  req hn := (names_nil' hn).elim
  un hn := (names_nil' hn).elim
  bin hn := (names_nil' hn).elim
  call hn := (names_nil' hn).elim
  obj hn := (names_nil' hn).elim

/-- The four forms of a required expression of shape `ReqShape`, with the
arguments put for its parameters. -/
theorem ReqShape.form {ps : List (Param S)} {r : Expr S} {es : List (Expr S)} (h : ReqShape ps r)
    (hnd : (ps.map Param.name).Nodup) (hl : es.length = ps.length) :
    (∃ u a e₀, r = .un u (.var a) ∧ es = [e₀] ∧
        r.substVars ((ps.map Param.name).zip es) = .un u e₀) ∨
    (∃ o a b e₁ e₂, r = .bin o (.var a) (.var b) ∧ es = [e₁, e₂] ∧
        r.substVars ((ps.map Param.name).zip es) = .bin o e₁ e₂) ∨
    (∃ f ts es₀, r = .call f ts es₀ ∧ ts = ps.map Param.ty ∧
        r.substVars ((ps.map Param.name).zip es) = .call f ts es) ∨
    (∃ p rest e₀ es', ps = p :: rest ∧ r = .ocall p.ty (.var p.name) (rest.map fun p => .var p.name) ∧
        es = e₀ :: es' ∧ r.substVars ((ps.map Param.name).zip es) = .ocall p.ty e₀ es') := by
  cases r with
  | un u x =>
    cases x <;> simp only [ReqShape] at h
    rename_i a
    rcases ps with _ | ⟨p, _ | ⟨_, _⟩⟩ <;> simp at h
    rcases es with _ | ⟨e₀, _ | _⟩ <;> simp at hl
    subst h
    refine .inl ⟨u, _, e₀, rfl, rfl, ?_⟩
    simp only [List.map_cons, List.map_nil, List.zip_cons_cons, List.zip_nil_left, Expr.substVars]
    rw [lookup_hd]
    rfl
  | bin o x y =>
    cases x <;> cases y <;> simp only [ReqShape] at h
    rename_i a b
    rcases ps with _ | ⟨p, _ | ⟨q, _ | _⟩⟩ <;> simp at h
    rcases es with _ | ⟨e₁, _ | ⟨e₂, _ | _⟩⟩ <;> simp at hl
    obtain ⟨rfl, rfl⟩ := h
    have hne : q.name ≠ p.name := by
      intro hh; simp [hh] at hnd
    refine .inr (.inl ⟨o, _, _, e₁, e₂, rfl, rfl, ?_⟩)
    simp only [List.map_cons, List.map_nil, List.zip_cons_cons, List.zip_nil_left, Expr.substVars]
    rw [lookup_hd, lookup_tl _ _ hne, lookup_hd]
    rfl
  | call f ts es₀ =>
    obtain ⟨rfl, rfl⟩ := h
    refine .inr (.inr (.inl ⟨f, _, _, rfl, rfl, ?_⟩))
    simp only [Expr.substVars]
    have := substVarsL_vars hnd (by simpa using hl.symm)
    rw [List.map_map] at this
    exact congrArg _ this
  | ocall τ x es₀ =>
    cases x <;> simp only [ReqShape] at h
    obtain ⟨p, rest, rfl, rfl, rfl, rfl⟩ := h
    rcases es with _ | ⟨e₀, es'⟩
    · simp at hl
    refine .inr (.inr (.inr ⟨p, rest, e₀, es', rfl, rfl, rfl, ?_⟩))
    simp only [List.map_cons] at hnd
    rw [List.nodup_cons] at hnd
    simp only [List.map_cons, List.zip_cons_cons, Expr.substVars]
    have h1 := substVarsL_vars hnd.2 (es := es') (by simpa using hl.symm)
    rw [← substVarsL_cons_notin (x := p.name) (e := e₀) hnd.1, List.map_map] at h1
    rw [lookup_hd]
    exact congrArg _ h1
  | _ => exact h.elim

theorem ReqShape.args {ps : List (Param S)} {r : Expr S} {es : List (Expr S)} (h : ReqShape ps r)
    (hnd : (ps.map Param.name).Nodup) (hl : es.length = ps.length) :
    (r.substVars ((ps.map Param.name).zip es)).args = es := by
  rcases h.form hnd hl with ⟨_, _, _, _, rfl, hf⟩ | ⟨_, _, _, _, _, _, rfl, hf⟩ |
      ⟨_, _, _, _, _, hf⟩ | ⟨_, _, _, _, _, _, rfl, hf⟩ <;> rw [hf] <;> rfl

theorem ReqShape.not_cast {ps : List (Param S)} {r : Expr S} {es : List (Expr S)} (h : ReqShape ps r)
    (hnd : (ps.map Param.name).Nodup) (hl : es.length = ps.length) {τ : Ty S} {x : Expr S} :
    r.substVars ((ps.map Param.name).zip es) ≠ .cast τ x := by
  rcases h.form hnd hl with ⟨_, _, _, _, _, hf⟩ | ⟨_, _, _, _, _, _, _, hf⟩ |
      ⟨_, _, _, _, _, hf⟩ | ⟨_, _, _, _, _, _, _, hf⟩ <;> rw [hf] <;> simp

/-- Argument lists each of whose members has at most one type have at most
one list of types. -/
theorem targs_unique {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} :
    ∀ {es : List (Expr S)} {ts ts' : List (Ty S)},
      (∀ a ∈ es, ∀ {σ σ' : Ty S}, Typed P Δ Γ a σ → Typed P Δ Γ a σ' → σ = σ') →
      TArgs P Δ Γ es ts → TArgs P Δ Γ es ts' → ts = ts'
  | [], _, _, _, h1, h2 => by cases h1; cases h2; rfl
  | a :: es, _, _, ih, h1, h2 => by
    cases h1 with
    | cons k1 t1 =>
      cases h2 with
      | cons k2 t2 =>
        rw [ih a (List.mem_cons_self ..) k1 k2,
          targs_unique (fun b hb => ih b (List.mem_cons_of_mem _ hb)) t1 t2]

/-- Uniqueness of types at the immediate subexpressions of `e`. -/
abbrev ArgsUnique (P : List (Decl S)) (Δ : List (Constr S)) (Γ : Ctx S) (e : Expr S) : Prop :=
  ∀ a ∈ e.args, ∀ {σ σ' : Ty S}, Typed P Δ Γ a σ → Typed P Δ Γ a σ' → σ = σ'

/-- Two derivations by T-Req: `OneReq.req`, at the arguments, which the shape
reads off the expression and whose types are unique by `ih`. -/
theorem req_req {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} (hS : Shaped P Δ)
    (hR : OneReq P Δ) {e : Expr S} {τ τ' : Ty S} {ps ps' : List (Param S)} {rs rs' : List (Req S)}
    {r r' : Expr S} {es es' : List (Expr S)} (ih : ArgsUnique P Δ Γ e)
    (hn : Names P Δ (.requires ps rs)) (hr : (⟨r, .sameAs, τ⟩ : Req S) ∈ rs)
    (ha : TArgs P Δ Γ es (ps.map Param.ty)) (he : e = r.substVars ((ps.map Param.name).zip es))
    (hn' : Names P Δ (.requires ps' rs')) (hr' : (⟨r', .sameAs, τ'⟩ : Req S) ∈ rs')
    (ha' : TArgs P Δ Γ es' (ps'.map Param.ty))
    (he' : e = r'.substVars ((ps'.map Param.name).zip es')) : τ = τ' := by
  obtain ⟨hnd, hsh⟩ := hS hn
  obtain ⟨hnd', hsh'⟩ := hS hn'
  have hl : es.length = ps.length := by simpa using ha.length
  have hl' : es'.length = ps'.length := by simpa using ha'.length
  have h1 : e.args = es := by rw [he]; exact (hsh _ hr : ReqShape ps r).args hnd hl
  have h2 : e.args = es' := by rw [he']; exact (hsh' _ hr' : ReqShape ps' r').args hnd' hl'
  have hes : es' = es := h2.symm.trans h1
  subst hes
  have hty := targs_unique (fun a ha => ih a (h1 ▸ ha)) ha ha'
  exact hR.req hn hr hn' hr' hty es' hl (he.symm.trans he')

/-- A cast has the type it is annotated with, by T-Cast or T-Conv; T-Req
types no cast (`ReqShape`). -/
theorem cast_ty {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} (hS : Shaped P Δ)
    {τ τ' : Ty S} {x : Expr S} (h : Typed P Δ Γ (.cast τ x) τ') : τ' = τ := by
  cases h with
  | T_Cast => rfl
  | T_Conv _ _ _ he => injection he with h; exact h.symm
  | T_Req hn hr ha he =>
    obtain ⟨hnd, hsh⟩ := hS hn
    exact absurd he.symm ((hsh _ hr : ReqShape _ _).not_cast hnd (by simpa using ha.length))

/-- A derivation by T-Req against any other: by the shape, the expression is
an operator, a call or a call of an object, and `OneReq` gives the type. -/
theorem req_left {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} (hS : Shaped P Δ)
    (hR : OneReq P Δ) {e : Expr S} {τ τ' : Ty S} {ps : List (Param S)} {rs : List (Req S)}
    {r : Expr S} {es : List (Expr S)} (ih : ArgsUnique P Δ Γ e)
    (hn : Names P Δ (.requires ps rs)) (hr : (⟨r, .sameAs, τ⟩ : Req S) ∈ rs)
    (ha : TArgs P Δ Γ es (ps.map Param.ty)) (he : e = r.substVars ((ps.map Param.name).zip es))
    (h2 : Typed P Δ Γ e τ') : τ = τ' := by
  obtain ⟨hnd, hsh⟩ := hS hn
  have hl : es.length = ps.length := by simpa using ha.length
  rcases (hsh _ hr : ReqShape ps r).form hnd hl with ⟨u, a, e₀, rfl, rfl, hf⟩ |
      ⟨o, a, b, e₁, e₂, rfl, rfl, hf⟩ | ⟨f, ts, es₀, rfl, rfl, hf⟩ |
      ⟨p, rest, e₀, es', rfl, rfl, rfl, hf⟩
  · rw [hf] at he; subst he
    cases h2 with
    | T_Req hn' hr' ha' he' => exact req_req hS hR ih hn hr ha hf.symm hn' hr' ha' he'
    | T_Conv _ _ _ he' => cases he'
    | T_Un hu h0 =>
      have hty := targs_unique (fun a' ha' => ih a' ha') ha (.cons h0 .nil)
      exact hR.un hn hr hty hu
  · rw [hf] at he; subst he
    cases h2 with
    | T_Req hn' hr' ha' he' => exact req_req hS hR ih hn hr ha hf.symm hn' hr' ha' he'
    | T_Conv _ _ _ he' => cases he'
    | T_Op ho h₁ h₂ =>
      have hty := targs_unique (fun a' ha' => ih a' ha') ha (.cons h₁ (.cons h₂ .nil))
      exact hR.bin hn hr hty ho
  · rw [hf] at he; subst he
    cases h2 with
    | T_Req hn' hr' ha' he' => exact req_req hS hR ih hn hr ha hf.symm hn' hr' ha' he'
    | T_Conv _ _ _ he' => cases he'
    | T_Call hm hts _ => exact hR.call hn hr (.inl ⟨_, _, hm, hts⟩)
    | T_Use hm hl' _ hts _ hτ => exact hR.call hn hr (.inr ⟨_, _, _, _, _, _, hm, hl', hts, hτ⟩)
  · rw [hf] at he
    generalize hσ : p.ty = σ at he
    subst he
    simp only [List.map_cons] at ha
    cases ha with
    | cons h₀ ha₁ =>
    cases h2 with
    | T_Req hn' hr' ha' he' =>
      subst hσ
      exact req_req hS hR ih hn hr (.cons h₀ ha₁) hf.symm hn' hr' ha' he'
    | T_Conv _ _ _ he' => cases he'
    | T_ObjCall _ hm hta =>
      have hty := targs_unique (fun a' ha' => ih a' (List.mem_cons_of_mem _ ha')) ha₁ hta
      exact hR.obj hn hr rfl (.inl ⟨_, _, _, _, hσ, hm, hty⟩)
    | T_ObjUse _ hm hl' _ hta hτ =>
      have hty := targs_unique (fun a' ha' => ih a' (List.mem_cons_of_mem _ ha')) ha₁ hta
      exact hR.obj hn hr rfl (.inr ⟨_, _, _, _, _, _, _, _, hσ, hm, hl', hty, hτ⟩)

/-- One step of `typed_unique'`: the rules at `e`, given uniqueness at its
immediate subexpressions. -/
theorem typed_step {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} (hU : Unique3 P)
    (hO : OneType P) (hS : Shaped P Δ) (hR : OneReq P Δ) {e : Expr S} {τ τ' : Ty S}
    (ih : ArgsUnique P Δ Γ e) (h1 : Typed P Δ Γ e τ) (h2 : Typed P Δ Γ e τ') : τ = τ' := by
  have k1 := h1
  cases h1 with
  | T_Req hn hr ha he => exact req_left hS hR ih hn hr ha he h2
  | T_Conv _ _ _ he => subst he; exact (cast_ty hS h2).symm
  | T_Cast => exact (cast_ty hS h2).symm
  | T_Var l1 =>
    cases h2 with
    | T_Var l2 => rw [l1] at l2; exact Option.some.inj l2
    | T_Req hn hr ha he => exact (req_left hS hR ih hn hr ha he k1).symm
    | T_Conv _ _ _ he => cases he
  | T_Const c1 =>
    cases h2 with
    | T_Const c2 => subst c1 c2; rfl
    | T_Req hn hr ha he => exact (req_left hS hR ih hn hr ha he k1).symm
    | T_Conv _ _ _ he => cases he
  | T_Un u1 e1 =>
    cases h2 with
    | T_Un u2 e2 =>
      cases ih _ (by simp [Expr.args]) e1 e2
      rw [u1] at u2; cases u2; rfl
    | T_Req hn hr ha he => exact (req_left hS hR ih hn hr ha he k1).symm
    | T_Conv _ _ _ he => cases he
  | T_Op o1 a1 b1 =>
    cases h2 with
    | T_Op o2 a2 b2 =>
      cases ih _ (by simp [Expr.args]) a1 a2
      cases ih _ (by simp [Expr.args]) b1 b2
      rw [o1] at o2; cases o2; rfl
    | T_Req hn hr ha he => exact (req_left hS hR ih hn hr ha he k1).symm
    | T_Conv _ _ _ he => cases he
  | T_POp o1 a1 b1 =>
    cases h2 with
    | T_POp o2 a2 b2 =>
      cases ih _ (by simp [Expr.args]) a1 a2
      cases ih _ (by simp [Expr.args]) b1 b2
      rw [o1] at o2; cases o2; rfl
    | T_Req hn hr ha he => exact (req_left hS hR ih hn hr ha he k1).symm
    | T_Conv _ _ _ he => cases he
  | T_Choice _ a1 _ =>
    cases h2 with
    | T_Choice _ a2 _ => exact ih _ (by simp [Expr.args]) a1 a2
    | T_Req hn hr ha he => exact (req_left hS hR ih hn hr ha he k1).symm
    | T_Conv _ _ _ he => cases he
  | T_Call hm hts _ =>
    have r1 : Returns P _ _ _ := .inl ⟨_, _, hm, hts⟩
    cases h2 with
    | T_Call hm' hts' _ => exact hO r1 (.inl ⟨_, _, hm', hts'⟩)
    | T_Use hm' hl' _ hts' _ hτ' => exact hO r1 (.inr ⟨_, _, _, _, _, _, hm', hl', hts', hτ'⟩)
    | T_Req hn hr ha he => exact (req_left hS hR ih hn hr ha he k1).symm
    | T_Conv _ _ _ he => cases he
  | T_Use hm hl _ hts _ hτ =>
    have r1 : Returns P _ _ _ := .inr ⟨_, _, _, _, _, _, hm, hl, hts, hτ⟩
    cases h2 with
    | T_Call hm' hts' _ => exact hO r1 (.inl ⟨_, _, hm', hts'⟩)
    | T_Use hm' hl' _ hts' _ hτ' => exact hO r1 (.inr ⟨_, _, _, _, _, _, hm', hl', hts', hτ'⟩)
    | T_Req hn hr ha he => exact (req_left hS hR ih hn hr ha he k1).symm
    | T_Conv _ _ _ he => cases he
  | T_ObjCall _ m1 _ =>
    cases h2 with
    | T_ObjCall _ m2 _ =>
      obtain ⟨-, -, c⟩ := hU.struct m1 m2
      cases c; rfl
    | T_Req hn hr ha he => exact (req_left hS hR ih hn hr ha he k1).symm
    | T_Conv _ _ _ he => cases he
  | T_ObjUse _ m1 _ _ _ t1 =>
    cases h2 with
    | T_ObjUse _ m2 _ _ _ t2 =>
      obtain ⟨hh, -, c⟩ := hU.struct m1 m2
      cases hh; cases c; subst t1 t2; rfl
    | T_Req hn hr ha he => exact (req_left hS hR ih hn hr ha he k1).symm
    | T_Conv _ _ _ he => cases he
  | T_Agg =>
    cases h2 with
    | T_Agg => rfl
    | T_Req hn hr ha he => exact (req_left hS hR ih hn hr ha he k1).symm
    | T_Conv _ _ _ he => cases he
  | T_AggUse =>
    cases h2 with
    | T_AggUse => rfl
    | T_Req hn hr ha he => exact (req_left hS hR ih hn hr ha he k1).symm
    | T_Conv _ _ _ he => cases he
  | T_Mem _ m1 f1 =>
    cases h2 with
    | T_Mem _ m2 f2 =>
      obtain ⟨-, rfl, -⟩ := hU.struct m1 m2
      rw [f1] at f2; exact Option.some.inj f2
    | T_Req hn hr ha he => exact (req_left hS hR ih hn hr ha he k1).symm
    | T_Conv _ _ _ he => cases he
  | T_MemUse _ m1 _ f1 t1 =>
    cases h2 with
    | T_MemUse _ m2 _ f2 t2 =>
      obtain ⟨hh, rfl, -⟩ := hU.struct m1 m2
      cases hh
      rw [f1] at f2; cases f2; subst t1 t2; rfl
    | T_Req hn hr ha he => exact (req_left hS hR ih hn hr ha he k1).symm
    | T_Conv _ _ _ he => cases he
  | T_Cid =>
    cases h2 with
    | T_Cid => rfl
    | T_Req hn hr ha he => exact (req_left hS hR ih hn hr ha he k1).symm
    | T_Conv _ _ _ he => cases he

/-- **Uniqueness of types**, at any constraint: under `Unique3` and
`OneType` (the declarations), `Shaped` (clause 2a at what `Δ` names) and
`OneReq` (the requirements `Δ` names), an expression has at most one type. -/
theorem typed_unique' {P : List (Decl S)} {Δ : List (Constr S)} (hU : Unique3 P) (hO : OneType P)
    (hS : Shaped P Δ) (hR : OneReq P Δ) {Γ : Ctx S} (e : Expr S) {τ τ' : Ty S}
    (h1 : Typed P Δ Γ e τ) (h2 : Typed P Δ Γ e τ') : τ = τ' :=
  typed_step hU hO hS hR (fun a _ _ _ k1 k2 => typed_unique' hU hO hS hR a k1 k2) h1 h2
termination_by sizeOf e
decreasing_by exact Expr.sizeOf_arg ‹_›

/-- `typed_unique` is the case `Δ = []` of `typed_unique'`. -/
example {P : List (Decl S)} (hU : Unique3 P) (hO : OneType P) {Γ : Ctx S} (e : Expr S)
    {τ τ' : Ty S} (h1 : Typed P [] Γ e τ) (h2 : Typed P [] Γ e τ') : τ = τ' :=
  typed_unique' hU hO shaped_nil oneReq_nil e h1 h2

/-- What `Δ` names lies in a list `L` that holds `Δ` and is closed under
unfolding the concepts of `P`. -/
theorem names_closed {P : List (Decl S)} {Δ : List (Constr S)} {L : List (Constr S)}
    (hΔ : ∀ Q ∈ Δ, Q ∈ L)
    (hcl : ∀ {C : Name} {σs : List (Ty S)} {αs : List Name} {Qs : List (Constr S)} {Q : Constr S},
      Constr.concept C σs ∈ L → Decl.concept αs C Qs ∈ P → Q ∈ Qs →
      Q.subst (TSubst.mk αs σs) ∈ L) :
    ∀ {Q : Constr S}, Names P Δ Q → Q ∈ L
  | _, .here hm => hΔ _ hm
  | _, .unfold hN hc hq rfl => hcl (names_closed hΔ hcl hN) hc hq

/-- `Shaped` follows from admission: in well-formed declarations, if the
constraints `Δ` have the shape (as `QOK` gives for a header), so has what
they name. -/
theorem shaped_of_wf {P : List (Decl S)} {Δ : List (Constr S)} (hW : WF P)
    (hΔ : ∀ Q ∈ Δ, Q.Shaped) : Shaped P Δ :=
  fun hn => names_shaped (fun _ h => h) hW hΔ hn

namespace Listings
open Four

/-- **The hypothesis has content.**  `twoReq` fails `OneReq`: its two
requirements over `T a` put `~a` at `T` and at `U`. -/
theorem not_oneReq_twoReq : ¬ OneReq ([] : List (Decl S4)) [twoReq] := fun hR =>
  absurd (hR.req (Names.here (List.Mem.head _)) (List.Mem.head _) (Names.here (List.Mem.head _))
    (List.Mem.tail _ (List.Mem.head _)) rfl [var "x"] rfl rfl) (by simp)

/-! ## Listings 3 and 4: the constraints of `bit_not` and `times`

Each of the two headers names one `requires`, of one `same_as` requirement,
over a parameter of a type parameter's type: `~a` over `T a`
(`HasBitFlip<T>`), `f(a)` over `const F f, T a` (`IsEndomorphism<F, T>`).
So `req` holds as one requirement against itself, and `un`, `obj` hold
vacuously, as no rule for an operator or a call operator types an
expression at a type parameter.  Stated at every `P` among the declarations
of Listing 4, so at the declarations before each template. -/

abbrev bitFlipReq : Constr S4 :=
  .requires [val (tv "T") "a"] [⟨.un .compl (var "a"), .sameAs, tv "T"⟩]

abbrev endoReq : Constr S4 :=
  .requires [cst (tv "F") "f", val (tv "T") "a"]
    [⟨.ocall (tv "F") (var "f") [var "a"], .sameAs, tv "T"⟩]

theorem names_bitFlip {P : List (Decl S4)} (hsub : ∀ d, d ∈ P → d ∈ decls4) {Q : Constr S4}
    (h : Names P [.concept "HasBitFlip" [tv "T"]] Q) :
    Q ∈ [.concept "HasBitFlip" [tv "T"], .concept "copy_constructible" [tv "T"], bitFlipReq] := by
  refine names_closed (fun Q hQ => by simp at hQ; simp [hQ]) ?_ h
  intro C σs αs Qs Q hL hc hq
  have hc4 := hsub _ hc
  simp [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, euclidD,
    gcdD, timesOverD] at hc4 hL
  rcases hc4 with ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ <;>
    simp at hL <;> subst hL <;> simp at hq ⊢
  rcases hq with rfl | rfl <;>
    simp [Constr.subst, Ty.substL, Ty.subst, TSubst.mk, List.lookup, Param.subst, Req.subst,
      Expr.subst]

theorem names_endo {P : List (Decl S4)} (hsub : ∀ d, d ∈ P → d ∈ decls4) {Q : Constr S4}
    (h : Names P [.concept "IsEndomorphism" [tv "F", tv "T"]] Q) :
    Q ∈ [.concept "IsEndomorphism" [tv "F", tv "T"], .concept "copy_constructible" [tv "F"],
      .concept "copyable" [tv "T"], endoReq] := by
  refine names_closed (fun Q hQ => by simp at hQ; simp [hQ]) ?_ h
  intro C σs αs Qs Q hL hc hq
  have hc4 := hsub _ hc
  simp [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, euclidD,
    gcdD, timesOverD] at hc4 hL
  rcases hc4 with ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ <;>
    simp at hL <;> subst hL <;> simp at hq ⊢
  rcases hq with rfl | rfl | rfl <;>
    simp [Constr.subst, Ty.substL, Ty.subst, TSubst.mk, List.lookup, Param.subst, Req.subst,
      Expr.subst, Expr.substL]

/-- **`OneReq` for the header of `bit_not`** (Listing 3), at every `P` among
the declarations of Listing 4. -/
theorem oneReq_bitNot {P : List (Decl S4)} (hsub : ∀ d, d ∈ P → d ∈ decls4) :
    OneReq P [.concept "HasBitFlip" [tv "T"]] := by
  have key : ∀ {ps : List (Param S4)} {rs : List (Req S4)},
      Names P [.concept "HasBitFlip" [tv "T"]] (.requires ps rs) →
      ps = [val (tv "T") "a"] ∧ rs = [⟨.un .compl (var "a"), .sameAs, tv "T"⟩] := fun hn => by
    have := names_bitFlip hsub hn
    simpa using this
  refine ⟨?_, ?_, ?_, ?_, ?_⟩
  · intro ps ps' rs rs' r r' τ τ' hn hr hn' hr' _ _ _ _
    obtain ⟨rfl, rfl⟩ := key hn
    obtain ⟨rfl, rfl⟩ := key hn'
    simp at hr hr'
    rw [hr.2, hr'.2]
  · intro ps rs u a τ b₁ b hn _ hty _
    obtain ⟨rfl, rfl⟩ := key hn
    simp at hty
  · intro ps rs o a a' τ b₁ b₂ b hn hr _ _
    obtain ⟨rfl, rfl⟩ := key hn
    simp at hr
  · intro ps rs f ts es τ τ' hn hr _
    obtain ⟨rfl, rfl⟩ := key hn
    simp at hr
  · intro ps rs σ a es τ τ' ts hn hr _ _
    obtain ⟨rfl, rfl⟩ := key hn
    simp at hr

/-- **`OneReq` for the header of `times`** (Listings 3 and 4), at every `P`
among the declarations of Listing 4. -/
theorem oneReq_times {P : List (Decl S4)} (hsub : ∀ d, d ∈ P → d ∈ decls4) :
    OneReq P [.concept "IsEndomorphism" [tv "F", tv "T"]] := by
  have key : ∀ {ps : List (Param S4)} {rs : List (Req S4)},
      Names P [.concept "IsEndomorphism" [tv "F", tv "T"]] (.requires ps rs) →
      ps = [cst (tv "F") "f", val (tv "T") "a"] ∧
        rs = [⟨.ocall (tv "F") (var "f") [var "a"], .sameAs, tv "T"⟩] := fun hn => by
    have := names_endo hsub hn
    simpa using this
  refine ⟨?_, ?_, ?_, ?_, ?_⟩
  · intro ps ps' rs rs' r r' τ τ' hn hr hn' hr' _ _ _ _
    obtain ⟨rfl, rfl⟩ := key hn
    obtain ⟨rfl, rfl⟩ := key hn'
    simp at hr hr'
    rw [hr.2, hr'.2]
  · intro ps rs u a τ b₁ b hn hr _ _
    obtain ⟨rfl, rfl⟩ := key hn
    simp at hr
  · intro ps rs o a a' τ b₁ b₂ b hn hr _ _
    obtain ⟨rfl, rfl⟩ := key hn
    simp at hr
  · intro ps rs f ts es τ τ' hn hr _
    obtain ⟨rfl, rfl⟩ := key hn
    simp at hr
  · intro ps rs σ a es τ τ' ts hn _ hty hR
    obtain ⟨rfl, rfl⟩ := key hn
    simp at hty
    obtain ⟨rfl, -⟩ := hty
    rcases hR with ⟨_, _, _, _, h, _⟩ | ⟨_, _, _, _, _, _, _, _, h, _⟩ <;> cases h

theorem shaped_bitNot {P : List (Decl S4)} (hsub : ∀ d, d ∈ P → d ∈ decls4) :
    Shaped P [.concept "HasBitFlip" [tv "T"]] := fun hn => by
  have := names_bitFlip hsub hn
  simp at this
  obtain ⟨rfl, rfl⟩ := this
  simp [ReqShape]

theorem shaped_times {P : List (Decl S4)} (hsub : ∀ d, d ∈ P → d ∈ decls4) :
    Shaped P [.concept "IsEndomorphism" [tv "F", tv "T"]] := fun hn => by
  have := names_endo hsub hn
  simp at this
  obtain ⟨rfl, rfl⟩ := this
  simp only [List.map_cons, List.map_nil, List.mem_cons, List.mem_nil_iff, or_false,
    forall_eq, ReqShape]
  exact ⟨by decide, _, _, rfl, rfl, rfl, rfl⟩

/-- **One type in the bodies of Listings 3 and 4**: under the header of
`bit_not` or of `times`, among the declarations of Listing 4, an expression
has at most one type. -/
theorem typed_unique_headers {Γ : Ctx S4} (e : Expr S4) {τ τ' : Ty S4} :
    (Typed decls4 [.concept "HasBitFlip" [tv "T"]] Γ e τ →
      Typed decls4 [.concept "HasBitFlip" [tv "T"]] Γ e τ' → τ = τ') ∧
    (Typed decls4 [.concept "IsEndomorphism" [tv "F", tv "T"]] Γ e τ →
      Typed decls4 [.concept "IsEndomorphism" [tv "F", tv "T"]] Γ e τ' → τ = τ') :=
  ⟨typed_unique' unique4 oneType4 (shaped_bitNot fun _ h => h) (oneReq_bitNot fun _ h => h) e,
   typed_unique' unique4 oneType4 (shaped_times fun _ h => h) (oneReq_times fun _ h => h) e⟩

end Listings

end Jlt.Featherweight
