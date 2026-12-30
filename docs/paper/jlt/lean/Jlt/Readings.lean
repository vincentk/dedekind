import Jlt.Featherweight

/-!
# Readings of the printed listings

Three notations of the printed listings that the grammar of
`Jlt.Featherweight` does not have, each read into the grammar by an
equivalence the standard states, and the listings' terms shown to be the
readings of what is printed.

* A user-defined literal `n_X` is a call of its literal operator,
  `operator""_X(nULL)` ([lex.ext]/3 (to verify)): `Expr.udl`.  Where the
  literal operator is a declaration `litOp` of the program, the call has
  exactly the value of the constant that the cast gives (`udl_iff`).
* A type-constraint `template <C T>` is `template <typename T> requires C<T>`
  ([temp.param]/4, [temp.constr.decl]/3 (to verify)): `SHeader.read`.
* Explicit template arguments `f<σ̄>(ā)`: the call annotated with the
  parameter types of the template at `σ̄`, an argument `{}` read as the
  aggregate `τ{}` of its parameter's type `τ` ([dcl.init.list]/3.4 (to
  verify)): `Decl.explicitCall`.  It is typed by T-Use and evaluated by E-Use
  at the given `σ̄` (`explicit_typed`, `explicit_eval`).

A fourth notation, a concept as an expression, is a form of the grammar
(`Expr.cid`), not a reading; `cid_true_iff` says what its value is.

In `S4` there is no atom `unsigned long long`, the parameter type the
standard asks of a numeric literal operator ([over.literal]/3 (to verify)), so
no program over `S4` declares `operator""_b`; the listings write the constant,
which is the literal operator's value at its argument (`Listings.b8_udl`).
-/

set_option autoImplicit false

namespace Jlt.Featherweight

variable {S : Atoms}

/-! ## User-defined literals -/

/-- `constexpr b operator""_X(a n) { return static_cast<b>(n); }`, the literal
operator of a byte, with `a` the atom of its parameter. -/
def litOp (X : Name) (a b : S.A) : Decl S :=
  .func none (.atom b) X [⟨.val, .atom a, "n"⟩] (.ret (.cast b (.var "n")))

/-- `n_X`, read as `operator""_X(nULL)`: a call of the literal operator `X` at
the constant `c` of the atom `a` of its parameter. -/
def Expr.udl (X : Name) (a : S.A) (c : S.V) : Expr S := .call X [.atom a] [.const c]

theorem udl_typed {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} {X : Name} {a b : S.A}
    {c : S.V} (hd : litOp X a b ∈ P) (hc : S.atomOf c = a) :
    Typed P Δ Γ (Expr.udl X a c) (.atom b) :=
  .T_Call hd rfl (.cons (.T_Const hc) .nil)

theorem udl_eval {P : List (Decl S)} {η : Env S} {X : Name} {a b : S.A} {c : S.V}
    (hd : litOp X a b ∈ P) : Eval P η (Expr.udl X a c) (.atom (S.castFn b c)) :=
  .E_Call hd rfl (.cons .E_Const .nil)
    (.E_Return (.E_Cast (.E_Var (by simp [bindParams])) rfl))

/-- **The reading of a literal.**  Where the literal operator is the only
function of its name at its parameter type and no template has its name, the
literal has exactly the value of the constant `static_cast<b>(c)`. -/
theorem udl_iff {P : List (Decl S)} {η : Env S} {X : Name} {a b : S.A} {c : S.V}
    (hd : litOp X a b ∈ P)
    (hf : ∀ τ ps B, Decl.func none τ X ps B ∈ P → ps.map Param.ty = [.atom a] →
      Decl.func none τ X ps B = litOp X a b)
    (ht : ∀ h τ ps B, Decl.func (some h) τ X ps B ∉ P) (v : Value S) :
    Eval P η (Expr.udl X a c) v ↔ Eval P η (.const (S.castFn b c)) v := by
  constructor
  · intro h
    cases h with
    | E_Call hm hts ha hb =>
      have e := hf _ _ _ hm hts.symm
      simp only [litOp, Decl.func.injEq] at e
      obtain ⟨-, rfl, -, rfl, rfl⟩ := e
      cases ha with
      | cons h0 hn =>
        cases hn
        cases h0
        cases hb with
        | E_Return hr =>
          cases hr with
          | E_Cast hx hw =>
            cases hx with
            | E_Var hl =>
              simp [bindParams] at hl
              subst hl hw
              exact .E_Const
    | E_Use hm => exact absurd hm (ht _ _ _ _)
  · intro h
    cases h
    exact udl_eval hd

/-! ## Type-constraints -/

/-- A template parameter as written: `typename α`, or `C<τ̄> α` with a
type-constraint, `C` the concept and `τ̄` its further arguments. -/
structure TParam (S : Atoms) where
  name : Name
  constraint : Option (Name × List (Ty S))

/-- `template <P̄> [requires Q̄]` as written. -/
structure SHeader (S : Atoms) where
  params : List (TParam S)
  reqs : List (Constr S)

/-- The constraint a type-constraint introduces: `C<α, τ̄>`. -/
def TParam.constr (p : TParam S) : Option (Constr S) :=
  p.constraint.map fun c => .concept c.1 (.var p.name :: c.2)

/-- **The reading of a header**: each `C<τ̄> α` is `typename α`, and its
constraint `C<α, τ̄>` comes before those of the `requires`, in the order of
the parameters. -/
def SHeader.read (h : SHeader S) : Header S :=
  ⟨h.params.map TParam.name, h.params.filterMap TParam.constr ++ h.reqs⟩

/-- A header with no type-constraint is its own reading. -/
theorem SHeader.read_plain (αs : List Name) (Qs : List (Constr S)) :
    (SHeader.read ⟨αs.map fun α => ⟨α, none⟩, Qs⟩ : Header S) = ⟨αs, Qs⟩ := by
  simp [SHeader.read, TParam.constr, List.map_map, Function.comp_def]

/-! ## Explicit template arguments -/

/-- An argument as written: an expression, or `{}`. -/
inductive SArg (S : Atoms) where
  | expr : Expr S → SArg S
  | braces : SArg S

/-- An argument at the type `τ` of its parameter: `{}` is `τ{}`. -/
def SArg.read (τ : Ty S) : SArg S → Expr S
  | .expr e => e
  | .braces => .agg τ []

/-- **The reading of `f<σ̄>(ā)`** at the template `d` of `f`: the call
annotated with the types of the parameters at `σ̄`, each argument read at
its parameter's type. -/
def Decl.explicitCall (σs : List (Ty S)) (args : List (SArg S)) : Decl S → Option (Expr S)
  | .func (some h) _ f ps _ =>
    if σs.length = h.params.length then
      some (.call f (ps.map fun p => p.ty.subst (TSubst.mk h.params σs))
        (List.zipWith SArg.read (ps.map fun p => p.ty.subst (TSubst.mk h.params σs)) args))
    else none
  | _ => none

/-- `f<σ̄>(ā)` is typed by T-Use at the given `σ̄`. -/
theorem explicit_typed {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} {αs : List Name}
    {Qs : List (Constr S)} {τ : Ty S} {f : Name} {ps : List (Param S)} {B : Body S}
    {σs : List (Ty S)} {args : List (SArg S)} {e : Expr S}
    (hd : Decl.func (some ⟨αs, Qs⟩) τ f ps B ∈ P)
    (he : (Decl.func (some ⟨αs, Qs⟩) τ f ps B).explicitCall σs args = some e)
    (hQ : EntAll P Δ (Qs.map (Constr.subst (TSubst.mk αs σs))))
    (ha : TArgs P Δ Γ (List.zipWith SArg.read (ps.map fun p => p.ty.subst (TSubst.mk αs σs)) args)
      (ps.map fun p => p.ty.subst (TSubst.mk αs σs))) :
    Typed P Δ Γ e (τ.subst (TSubst.mk αs σs)) := by
  simp only [Decl.explicitCall] at he
  split at he
  · rename_i hl
    cases he
    exact .T_Use hd hl hQ rfl ha rfl
  · cases he

/-- `f<σ̄>(ā)` is evaluated by E-Use through the instance at the given `σ̄`. -/
theorem explicit_eval {P : List (Decl S)} {η : Env S} {h : Header S} {τ₀ τ : Ty S} {f : Name}
    {ps₀ ps : List (Param S)} {B₀ B : Body S} {σs : List (Ty S)} {args : List (SArg S)}
    {e : Expr S} {vs : List (Value S)} {v : Value S}
    (hd : Decl.func (some h) τ₀ f ps₀ B₀ ∈ P)
    (he : (Decl.func (some h) τ₀ f ps₀ B₀).explicitCall σs args = some e)
    (hi : (Decl.func (some h) τ₀ f ps₀ B₀).inst σs = some (.func none τ f ps B))
    (ha : EArgs P η (List.zipWith SArg.read (ps.map Param.ty) args) vs)
    (hb : EBody P (bindParams ps vs) B v) :
    Eval P η e v := by
  have hps : ps = ps₀.map (Param.subst (TSubst.mk h.params σs)) := by
    simp only [Decl.inst] at hi
    split at hi
    · simp only [Decl.subst, Option.some.injEq, Decl.func.injEq] at hi
      exact hi.2.2.2.1.symm
    · cases hi
  simp only [Decl.explicitCall] at he
  split at he
  · cases he
    have hts : ps₀.map (fun p => p.ty.subst (TSubst.mk h.params σs)) = ps.map Param.ty := by
      simp [hps, Param.subst, Function.comp_def]
    rw [hts]
    exact .E_Use hd hi rfl ha hb
  · cases he

/-! ## Concept-ids

The form `C<σ̄>` of `Jlt.Featherweight` (`Expr.cid`) is no reading: its value
depends on `⊩` at its point, which no rewriting into the grammar expresses. -/

/-- A concept-id has one value, that of its annotation. -/
theorem eval_cid {Pf : List (Decl S)} {η : Env S} {C : Name} {σs : List (Ty S)} {b : Bool}
    {v : Value S} (h : Eval Pf η (.cid C σs b) v) : v = .atom (S.ofBool b) := by
  cases h; rfl

/-- Where the condition `Expr.Sat` holds in the declarations `P` at the point
of `C<σ̄>`, the concept-id evaluates, in any declarations, to `true` exactly
when `⊩ C<σ̄>` holds in `P`. -/
theorem cid_true_iff {P Pf : List (Decl S)} {η : Env S} {C : Name} {σs : List (Ty S)} {b : Bool}
    (hs : (Expr.cid C σs b).Sat P) :
    Eval Pf η (.cid C σs b) (.atom S.tt) ↔ Ent P [] (.concept C σs) := by
  rw [← hs.2]
  constructor
  · intro h
    have e := eval_cid h
    injection e with e
    cases b
    · exact absurd e (by simp [Atoms.ofBool]; exact S.tt_ne_ff)
    · rfl
  · intro h
    subst h
    exact .E_Cid

/-! ## The listings' terms are the readings of what is printed -/

namespace Listings
open Four

/-- `0_b`, `5_b`, `6_b`: the constant `b8 n` is the value the literal operator
of the fixture, `static_cast<byte>(n)`, gives at an argument denoting `n`. -/
theorem b8_udl (n : Nat) (v : S4.V) (hv : Four.V.toNat v = n) :
    (b8 n : Expr S4) = .const (S4.castFn .byte v) := by
  subst hv; rfl

/-- `template <HasBitFlip T> constexpr T flip(T x) { return ~x; }`, read. -/
theorem flipTD_read : flipTD =
    .func (some (SHeader.read ⟨[⟨"T", some ("HasBitFlip", [])⟩], []⟩)) (tv "T") "flip"
      [val (tv "T") "x"] (.ret (.un .compl (var "x"))) := rfl

/-- `flip<byte>(e)`, read: the call at `byte`. -/
theorem flip_explicit (e : Expr S4) :
    flipTD.explicitCall [tByte] [.expr e] = some (.call "flip" [tByte] [e]) := rfl

/-- `times<std::bit_not<byte>, byte>({}, 6_b, 3uz)`, read: `{}` is
`bit_not<byte>{}`, at the type of the parameter `f`. -/
theorem times_explicit :
    timesD.explicitCall [tBitNot, tByte] [.braces, .expr (b8 6), .expr (uz 3)] =
      some (.call "times" [tBitNot, tByte, tSize] [.agg tBitNot [], b8 6, uz 3]) := rfl

end Listings

end Jlt.Featherweight
