import Jlt.Featherweight
import Jlt.Total
import Jlt.Instances

/-!
# What an evaluation asks of the limits of an implementation

The paper writes `bound(p)` for what a program `p` of FJlt asks of the
quantities by which the standard lets an implementation limit the programs it
processes ([implimits], [expr.const]).  This module measures one evaluation.

* `EvalN`, `EArgsN`, `EStepN`, `EBodyN`: the rules of `Eval`, `EArgs`, `EStep`,
  `EBody`, each derivation carrying two naturals, its *call depth* `d` and its
  *number of steps* `s`.  `EvalN.sound` and `Eval.costed`: they derive exactly
  what the rules without costs derive.
* `loop_steps`: a loop executes its step `S.count c` times, `c` the value of
  `n` read once before the first step.
* `ItemsCosted`, `tests_costed`: each test of an admitted program has a value,
  `true` or `false`, and a derivation of it with some depth and number of steps.
* `Program.WithinBound`, `bound_exists`, `Program.bound`, `within_bound`:
  there are naturals `(D, N)` within which every test of an admitted program
  has a derivation of its value; `Program.bound` chooses such a pair.
* `nest_depth`: the depth is **not** bounded by the number of declarations:
  it follows the depth of a type.  For each `k`, an admitted program of two declarations has a
  test whose every
  derivation has call depth at least `k + 1`: the call operator of a struct
  template applied to itself `k` times calls the one of its argument.
* `ovl_depths`: in an admitted program two derivations of one value of a test
  may have different call depths, and the one through the definition that
  the standard selects (the best viable candidate, `Ranking.Best`) may be the
  deeper: every derivation through the best function has call depth at least
  `3`, and one through the instance of a template that is not the best has
  call depth `2`.

The measures:

* The call depth counts the calls of definitions (E-Call, E-Use, E-Obj,
  E-ObjUse: a function, the instance of a template, a call operator, the call
  operator of an instance) active at once: the greatest number of call rules on
  one path from the root of the derivation.  It stands for the depth of nested
  constexpr function invocations, and, at the uses of templates, of nested
  template instantiations, quantities of [implimits]/2.38 and /2.41.
* The number of steps counts the rule applications of the derivation, each
  once, and each step of a loop by its own derivation.  It is at least the
  number of calls plus the number of executions of the bodies of loops; it
  stands for the number of full-expressions evaluated within a constant
  expression, [implimits]/2.39 and [expr.const]/5.7, which it bounds from above, since each full-expression
  evaluated is the root of a subderivation.

The derivation of a value is not unique: E-Call and E-Use may reach any
definition of the name at the annotated types (clause 2b asks only that two
give one value), so two derivations of one value may differ in their depth
and number of steps.  `bound_exists` is therefore stated with an existential:
for each test *some* derivation is within `(D, N)`.  That derivation need not
be the one the standard evaluates, which takes at each call the best viable
candidate, among the declarations visible there (`Jlt.Ordered`): by
`ovl_depths` it may be shorter.  `Program.bound` is therefore no bound on
the standard's evaluation, only on the rules'.
-/

set_option autoImplicit false

namespace Jlt.Featherweight

variable {S : Atoms}

/-- The greatest of `f 0, …, f (m - 1)`, and `0` for `m = 0`. -/
def maxBelow (f : Nat → Nat) : Nat → Nat
  | 0 => 0
  | m + 1 => max (maxBelow f m) (f m)

/-- `f 0 + … + f (m - 1)`. -/
def sumBelow (f : Nat → Nat) : Nat → Nat
  | 0 => 0
  | m + 1 => sumBelow f m + f m

theorem le_maxBelow (f : Nat → Nat) : ∀ {m k : Nat}, k < m → f k ≤ maxBelow f m
  | 0, _, h => absurd h (Nat.not_lt_zero _)
  | m + 1, k, h => by
    simp only [maxBelow]
    rcases Nat.lt_succ_iff_lt_or_eq.1 h with h | h
    · exact Nat.le_trans (le_maxBelow f h) (Nat.le_max_left _ _)
    · subst h; exact Nat.le_max_right _ _

/-! ## Evaluation with costs -/

mutual
/-- `η ⊢ e ⇓ v`, by a derivation of call depth `d` and `s` steps.  Each
constructor is the one of `Eval` of the same name. -/
inductive EvalN (P : List (Decl S)) : Env S → Expr S → Value S → Nat → Nat → Prop
  | E_Var {η : Env S} {x : Name} {v : Value S} :
      η.lookup x = some v → EvalN P η (.var x) v 0 1
  | E_Const {η : Env S} {c : S.V} : EvalN P η (.const c) (.atom c) 0 1
  | E_Un {η : Env S} {u : S.USym} {e : Expr S} {v w : S.V} {d s : Nat} :
      EvalN P η e (.atom v) d s → w = S.unFn u v → EvalN P η (.un u e) (.atom w) d (s + 1)
  | E_Op {η : Env S} {o : S.BSym} {e₁ e₂ : Expr S} {v₁ v₂ v : S.V} {d₁ s₁ d₂ s₂ : Nat} :
      EvalN P η e₁ (.atom v₁) d₁ s₁ → EvalN P η e₂ (.atom v₂) d₂ s₂ → v = S.binFn o v₁ v₂ →
      EvalN P η (.bin o e₁ e₂) (.atom v) (max d₁ d₂) (s₁ + s₂ + 1)
  | E_Div {η : Env S} {o : S.PSym} {e₁ e₂ : Expr S} {v₁ v₂ v : S.V} {d₁ s₁ d₂ s₂ : Nat} :
      EvalN P η e₁ (.atom v₁) d₁ s₁ → EvalN P η e₂ (.atom v₂) d₂ s₂ → S.pbinFn o v₁ v₂ = some v →
      EvalN P η (.pbin o e₁ e₂) (.atom v) (max d₁ d₂) (s₁ + s₂ + 1)
  | E_True {η : Env S} {e₀ e₁ e₂ : Expr S} {v : Value S} {d₀ s₀ d₁ s₁ : Nat} :
      EvalN P η e₀ (.atom S.tt) d₀ s₀ → EvalN P η e₁ v d₁ s₁ →
      EvalN P η (.cond e₀ e₁ e₂) v (max d₀ d₁) (s₀ + s₁ + 1)
  | E_False {η : Env S} {e₀ e₁ e₂ : Expr S} {v : Value S} {d₀ s₀ d₂ s₂ : Nat} :
      EvalN P η e₀ (.atom S.ff) d₀ s₀ → EvalN P η e₂ v d₂ s₂ →
      EvalN P η (.cond e₀ e₁ e₂) v (max d₀ d₂) (s₀ + s₂ + 1)
  /-- A call: the body one call deeper. -/
  | E_Call {η : Env S} {f : Name} {ts : List (Ty S)} {es : List (Expr S)} {τ : Ty S}
      {ps : List (Param S)} {B : Body S} {vs : List (Value S)} {v : Value S} {da sa db sb : Nat} :
      Decl.func none τ f ps B ∈ P → ts = ps.map Param.ty → EArgsN P η es vs da sa →
      EBodyN P (bindParams ps vs) B v db sb →
      EvalN P η (.call f ts es) v (max da (db + 1)) (sa + sb + 1)
  /-- A use of a template: the body of the instance one call deeper. -/
  | E_Use {η : Env S} {f : Name} {ts : List (Ty S)} {es : List (Expr S)} {h : Header S}
      {τ₀ : Ty S} {ps₀ : List (Param S)} {B₀ : Body S}
      {σs : List (Ty S)} {τ : Ty S} {ps : List (Param S)} {B' : Body S}
      {vs : List (Value S)} {v : Value S} {da sa db sb : Nat} :
      Decl.func (some h) τ₀ f ps₀ B₀ ∈ P →
      (Decl.func (some h) τ₀ f ps₀ B₀).inst σs = some (.func none τ f ps B') →
      ts = ps.map Param.ty →
      EArgsN P η es vs da sa → EBodyN P (bindParams ps vs) B' v db sb →
      EvalN P η (.call f ts es) v (max da (db + 1)) (sa + sb + 1)
  | E_Obj {η : Env S} {O : Name} {e : Expr S} {es : List (Expr S)} {ws : List (Value S)}
      {fs : List (Ty S × Name)} {τ : Ty S} {ps : List (Param S)} {B : Body S}
      {vs : List (Value S)} {v : Value S} {de se da sa db sb : Nat} :
      EvalN P η e (.tuple ws) de se → Decl.struct none O fs (some ⟨τ, ps, B⟩) ∈ P →
      EArgsN P η es vs da sa → EBodyN P (bindParams ps vs ++ bindFields fs ws) B v db sb →
      EvalN P η (.ocall (.str O) e es) v (max (max de da) (db + 1)) (se + sa + sb + 1)
  | E_ObjUse {η : Env S} {O : Name} {σs : List (Ty S)} {e : Expr S} {es : List (Expr S)}
      {ws : List (Value S)} {h : Header S} {fs₀ : List (Ty S × Name)} {c₀ : Option (CallOp S)}
      {fs : List (Ty S × Name)} {τ : Ty S}
      {ps : List (Param S)} {B : Body S} {vs : List (Value S)} {v : Value S} {de se da sa db sb : Nat} :
      EvalN P η e (.tuple ws) de se → Decl.struct (some h) O fs₀ c₀ ∈ P →
      (Decl.struct (some h) O fs₀ c₀).inst σs = some (.struct none O fs (some ⟨τ, ps, B⟩)) →
      EArgsN P η es vs da sa → EBodyN P (bindParams ps vs ++ bindFields fs ws) B v db sb →
      EvalN P η (.ocall (.app O σs) e es) v (max (max de da) (db + 1)) (se + sa + sb + 1)
  | E_Agg {η : Env S} {τ : Ty S} {es : List (Expr S)} {vs : List (Value S)} {d s : Nat} :
      EArgsN P η es vs d s → EvalN P η (.agg τ es) (.tuple vs) d (s + 1)
  | E_Mem {η : Env S} {τ : Ty S} {e : Expr S} {y : Name} {vs : List (Value S)} {O : Name}
      {h : Option (Header S)} {fs : List (Ty S × Name)} {c : Option (CallOp S)} {k : Nat}
      {v : Value S} {d s : Nat} :
      EvalN P η e (.tuple vs) d s → τ.head = some O → Decl.struct h O fs c ∈ P →
      fieldIdx fs y = some k → vs[k]? = some v → EvalN P η (.mem τ e y) v d (s + 1)
  | E_Cast {η : Env S} {τ : Ty S} {e : Expr S} {v w : Value S} {d s : Nat} :
      EvalN P η e v d s → w = v.conv τ → EvalN P η (.cast τ e) w d (s + 1)
  | E_Cid {η : Env S} {C : Name} {σs : List (Ty S)} {b : Bool} :
      EvalN P η (.cid C σs b) (.atom (S.ofBool b)) 0 1

inductive EArgsN (P : List (Decl S)) : Env S → List (Expr S) → List (Value S) → Nat → Nat → Prop
  | nil {η : Env S} : EArgsN P η [] [] 0 0
  | cons {η : Env S} {e : Expr S} {es : List (Expr S)} {v : Value S} {vs : List (Value S)}
      {d s ds ss : Nat} :
      EvalN P η e v d s → EArgsN P η es vs ds ss → EArgsN P η (e :: es) (v :: vs) (max d ds) (s + ss)

inductive EStepN (P : List (Decl S)) : Env S → Step S → Value S → Nat → Nat → Prop
  | E_Assign {η : Env S} {x : Name} {e : Expr S} {v : Value S} {d s : Nat} :
      EvalN P η e v d s → EStepN P η (.assign x e) v d (s + 1)
  | E_StepTrue {η : Env S} {e₀ e₁ e₂ : Expr S} {x y : Name} {v : Value S} {d₀ s₀ d₁ s₁ : Nat} :
      EvalN P η e₀ (.atom S.tt) d₀ s₀ → EvalN P η e₁ v d₁ s₁ →
      EStepN P η (.ite e₀ x e₁ y e₂) v (max d₀ d₁) (s₀ + s₁ + 1)
  | E_StepFalse {η : Env S} {e₀ e₁ e₂ : Expr S} {x y : Name} {v : Value S} {d₀ s₀ d₂ s₂ : Nat} :
      EvalN P η e₀ (.atom S.ff) d₀ s₀ → EvalN P η e₂ v d₂ s₂ →
      EStepN P η (.ite e₀ x e₁ y e₂) v (max d₀ d₂) (s₀ + s₂ + 1)

inductive EBodyN (P : List (Decl S)) : Env S → Body S → Value S → Nat → Nat → Prop
  | E_Decl {η : Env S} {σ : Ty S} {x : Name} {e : Expr S} {B : Body S} {v w : Value S}
      {d s d' s' : Nat} :
      EvalN P η e v d s → EBodyN P ((x, v) :: η) B w d' s' →
      EBodyN P η (.decl σ x e B) w (max d d') (s + s' + 1)
  | E_Return {η : Env S} {e : Expr S} {v : Value S} {d s : Nat} :
      EvalN P η e v d s → EBodyN P η (.ret e) v d (s + 1)
  | E_BranchTrue {η : Env S} {e₀ e₁ e₂ : Expr S} {v : Value S} {d₀ s₀ d₁ s₁ : Nat} :
      EvalN P η e₀ (.atom S.tt) d₀ s₀ → EvalN P η e₁ v d₁ s₁ →
      EBodyN P η (.ite e₀ e₁ e₂) v (max d₀ d₁) (s₀ + s₁ + 1)
  | E_BranchFalse {η : Env S} {e₀ e₁ e₂ : Expr S} {v : Value S} {d₀ s₀ d₂ s₂ : Nat} :
      EvalN P η e₀ (.atom S.ff) d₀ s₀ → EvalN P η e₂ v d₂ s₂ →
      EBodyN P η (.ite e₀ e₁ e₂) v (max d₀ d₂) (s₀ + s₂ + 1)
  /-- **E-Loop**: the number of executions of the step is `S.count c`, where
  `c` is the value of `n` in the environment before the first step (Rule 3:
  the step assigns only `x`, and `n ≠ x`).  The `k`th step has depth `dk k`
  and `sk k` steps; the loop the greatest of the depths and one more than the
  sum of the steps. -/
  | E_Loop {η : Env S} {i n x : Name} {s : Step S} {c : S.V} {w : Nat → Value S} {v : Value S}
      {dk sk : Nat → Nat} :
      η.lookup n = some (.atom c) → η.lookup x = some (w 0) →
      (∀ k, k < S.count c →
        EStepN P ((i, .atom (S.index k)) :: (x, w k) :: η) s (w (k + 1)) (dk k) (sk k)) →
      v = w (S.count c) →
      EBodyN P η (.loop i n s x) v (maxBelow dk (S.count c)) (sumBelow sk (S.count c) + 1)
end

/-! ## The costs forgotten, and found -/

mutual
/-- A derivation with costs is a derivation. -/
theorem EvalN.sound {P : List (Decl S)} {η : Env S} {e : Expr S} {v : Value S} {d s : Nat}
    (h : EvalN P η e v d s) : Eval P η e v :=
  match h with
  | .E_Var hl => .E_Var hl
  | .E_Const => .E_Const
  | .E_Un h1 hw => .E_Un (EvalN.sound h1) hw
  | .E_Op h1 h2 hv => .E_Op (EvalN.sound h1) (EvalN.sound h2) hv
  | .E_Div h1 h2 hv => .E_Div (EvalN.sound h1) (EvalN.sound h2) hv
  | .E_True h0 h1 => .E_True (EvalN.sound h0) (EvalN.sound h1)
  | .E_False h0 h2 => .E_False (EvalN.sound h0) (EvalN.sound h2)
  | .E_Call hm hts ha hb => .E_Call hm hts (EArgsN.sound ha) (EBodyN.sound hb)
  | .E_Use hm hi hts ha hb => .E_Use hm hi hts (EArgsN.sound ha) (EBodyN.sound hb)
  | .E_Obj he hm ha hb => .E_Obj (EvalN.sound he) hm (EArgsN.sound ha) (EBodyN.sound hb)
  | .E_ObjUse he hm hi ha hb =>
    .E_ObjUse (EvalN.sound he) hm hi (EArgsN.sound ha) (EBodyN.sound hb)
  | .E_Agg ha => .E_Agg (EArgsN.sound ha)
  | .E_Mem he hO hm hk hv => .E_Mem (EvalN.sound he) hO hm hk hv
  | .E_Cast h1 hw => .E_Cast (EvalN.sound h1) hw
  | .E_Cid => .E_Cid
termination_by structural h
theorem EArgsN.sound {P : List (Decl S)} {η : Env S} {es : List (Expr S)} {vs : List (Value S)}
    {d s : Nat} (h : EArgsN P η es vs d s) : EArgs P η es vs :=
  match h with
  | .nil => .nil
  | .cons he ha => .cons (EvalN.sound he) (EArgsN.sound ha)
termination_by structural h
theorem EStepN.sound {P : List (Decl S)} {η : Env S} {st : Step S} {v : Value S} {d s : Nat}
    (h : EStepN P η st v d s) : EStep P η st v :=
  match h with
  | .E_Assign he => .E_Assign (EvalN.sound he)
  | .E_StepTrue h0 h1 => .E_StepTrue (EvalN.sound h0) (EvalN.sound h1)
  | .E_StepFalse h0 h2 => .E_StepFalse (EvalN.sound h0) (EvalN.sound h2)
termination_by structural h
theorem EBodyN.sound {P : List (Decl S)} {η : Env S} {B : Body S} {v : Value S} {d s : Nat}
    (h : EBodyN P η B v d s) : EBody P η B v :=
  match h with
  | .E_Decl he hB => .E_Decl (EvalN.sound he) (EBodyN.sound hB)
  | .E_Return he => .E_Return (EvalN.sound he)
  | .E_BranchTrue h0 h1 => .E_BranchTrue (EvalN.sound h0) (EvalN.sound h1)
  | .E_BranchFalse h0 h2 => .E_BranchFalse (EvalN.sound h0) (EvalN.sound h2)
  | .E_Loop hn hx hst hv => .E_Loop hn hx (fun k hk => EStepN.sound (hst k hk)) hv
termination_by structural h
end

/-- The costs of the steps of a loop, chosen for each `k < m` from a
derivation of the `k`th step, and `0` beyond. -/
theorem choose_below {m : Nat} {R : Nat → Nat → Nat → Prop}
    (h : ∀ k, k < m → ∃ d s, R k d s) :
    ∃ dk sk : Nat → Nat, ∀ k, k < m → R k (dk k) (sk k) := by
  refine ⟨fun k => if hk : k < m then Classical.choose (h k hk) else 0,
    fun k => if hk : k < m then Classical.choose (Classical.choose_spec (h k hk)) else 0, ?_⟩
  intro k hk
  simp only [hk, ↓reduceDIte]
  exact Classical.choose_spec (Classical.choose_spec (h k hk))

mutual
/-- Every derivation has costs. -/
theorem Eval.costed {P : List (Decl S)} {η : Env S} {e : Expr S} {v : Value S}
    (h : Eval P η e v) : ∃ d s, EvalN P η e v d s :=
  match h with
  | .E_Var hl => ⟨_, _, .E_Var hl⟩
  | .E_Const => ⟨_, _, .E_Const⟩
  | .E_Un h1 hw =>
    let ⟨_, _, h1⟩ := Eval.costed h1
    ⟨_, _, .E_Un h1 hw⟩
  | .E_Op h1 h2 hv =>
    let ⟨_, _, h1⟩ := Eval.costed h1
    let ⟨_, _, h2⟩ := Eval.costed h2
    ⟨_, _, .E_Op h1 h2 hv⟩
  | .E_Div h1 h2 hv =>
    let ⟨_, _, h1⟩ := Eval.costed h1
    let ⟨_, _, h2⟩ := Eval.costed h2
    ⟨_, _, .E_Div h1 h2 hv⟩
  | .E_True h0 h1 =>
    let ⟨_, _, h0⟩ := Eval.costed h0
    let ⟨_, _, h1⟩ := Eval.costed h1
    ⟨_, _, .E_True h0 h1⟩
  | .E_False h0 h2 =>
    let ⟨_, _, h0⟩ := Eval.costed h0
    let ⟨_, _, h2⟩ := Eval.costed h2
    ⟨_, _, .E_False h0 h2⟩
  | .E_Call hm hts ha hb =>
    let ⟨_, _, ha⟩ := EArgs.costed ha
    let ⟨_, _, hb⟩ := EBody.costed hb
    ⟨_, _, .E_Call hm hts ha hb⟩
  | .E_Use hm hi hts ha hb =>
    let ⟨_, _, ha⟩ := EArgs.costed ha
    let ⟨_, _, hb⟩ := EBody.costed hb
    ⟨_, _, .E_Use hm hi hts ha hb⟩
  | .E_Obj he hm ha hb =>
    let ⟨_, _, he⟩ := Eval.costed he
    let ⟨_, _, ha⟩ := EArgs.costed ha
    let ⟨_, _, hb⟩ := EBody.costed hb
    ⟨_, _, .E_Obj he hm ha hb⟩
  | .E_ObjUse he hm hi ha hb =>
    let ⟨_, _, he⟩ := Eval.costed he
    let ⟨_, _, ha⟩ := EArgs.costed ha
    let ⟨_, _, hb⟩ := EBody.costed hb
    ⟨_, _, .E_ObjUse he hm hi ha hb⟩
  | .E_Agg ha =>
    let ⟨_, _, ha⟩ := EArgs.costed ha
    ⟨_, _, .E_Agg ha⟩
  | .E_Mem he hO hm hk hv =>
    let ⟨_, _, he⟩ := Eval.costed he
    ⟨_, _, .E_Mem he hO hm hk hv⟩
  | .E_Cast h1 hw =>
    let ⟨_, _, h1⟩ := Eval.costed h1
    ⟨_, _, .E_Cast h1 hw⟩
  | .E_Cid => ⟨_, _, .E_Cid⟩
termination_by structural h
theorem EArgs.costed {P : List (Decl S)} {η : Env S} {es : List (Expr S)} {vs : List (Value S)}
    (h : EArgs P η es vs) : ∃ d s, EArgsN P η es vs d s :=
  match h with
  | .nil => ⟨_, _, .nil⟩
  | .cons he ha =>
    let ⟨_, _, he⟩ := Eval.costed he
    let ⟨_, _, ha⟩ := EArgs.costed ha
    ⟨_, _, .cons he ha⟩
termination_by structural h
theorem EStep.costed {P : List (Decl S)} {η : Env S} {st : Step S} {v : Value S}
    (h : EStep P η st v) : ∃ d s, EStepN P η st v d s :=
  match h with
  | .E_Assign he =>
    let ⟨_, _, he⟩ := Eval.costed he
    ⟨_, _, .E_Assign he⟩
  | .E_StepTrue h0 h1 =>
    let ⟨_, _, h0⟩ := Eval.costed h0
    let ⟨_, _, h1⟩ := Eval.costed h1
    ⟨_, _, .E_StepTrue h0 h1⟩
  | .E_StepFalse h0 h2 =>
    let ⟨_, _, h0⟩ := Eval.costed h0
    let ⟨_, _, h2⟩ := Eval.costed h2
    ⟨_, _, .E_StepFalse h0 h2⟩
termination_by structural h
theorem EBody.costed {P : List (Decl S)} {η : Env S} {B : Body S} {v : Value S}
    (h : EBody P η B v) : ∃ d s, EBodyN P η B v d s :=
  match h with
  | .E_Decl he hB =>
    let ⟨_, _, he⟩ := Eval.costed he
    let ⟨_, _, hB⟩ := EBody.costed hB
    ⟨_, _, .E_Decl he hB⟩
  | .E_Return he =>
    let ⟨_, _, he⟩ := Eval.costed he
    ⟨_, _, .E_Return he⟩
  | .E_BranchTrue h0 h1 =>
    let ⟨_, _, h0⟩ := Eval.costed h0
    let ⟨_, _, h1⟩ := Eval.costed h1
    ⟨_, _, .E_BranchTrue h0 h1⟩
  | .E_BranchFalse h0 h2 =>
    let ⟨_, _, h0⟩ := Eval.costed h0
    let ⟨_, _, h2⟩ := Eval.costed h2
    ⟨_, _, .E_BranchFalse h0 h2⟩
  | .E_Loop hn hx hst hv =>
    let ⟨_, _, hk⟩ := choose_below (fun k hk => EStep.costed (hst k hk))
    ⟨_, _, .E_Loop hn hx hk hv⟩
termination_by structural h
end

/-- **Costs are a measure of derivations**: `Eval` derives `η ⊢ e ⇓ v` exactly
where some derivation with costs does. -/
theorem eval_iff_costed {P : List (Decl S)} {η : Env S} {e : Expr S} {v : Value S} :
    Eval P η e v ↔ ∃ d s, EvalN P η e v d s :=
  ⟨Eval.costed, fun ⟨_, _, h⟩ => h.sound⟩

theorem ebody_iff_costed {P : List (Decl S)} {η : Env S} {B : Body S} {v : Value S} :
    EBody P η B v ↔ ∃ d s, EBodyN P η B v d s :=
  ⟨EBody.costed, fun ⟨_, _, h⟩ => h.sound⟩

/-! ## The steps of a loop are counted before its first -/

theorem EStepN.steps_pos {P : List (Decl S)} {η : Env S} {st : Step S} {v : Value S} {d s : Nat}
    (h : EStepN P η st v d s) : 1 ≤ s := by
  cases h <;> omega

theorem le_sumBelow {f : Nat → Nat} : ∀ {m : Nat}, (∀ k, k < m → 1 ≤ f k) → m ≤ sumBelow f m
  | 0, _ => Nat.le_refl _
  | m + 1, h => by
    simp only [sumBelow]
    have := le_sumBelow (m := m) fun k hk => h k (Nat.lt_succ_of_lt hk)
    have := h m (Nat.lt_succ_self m)
    omega

/-- **A loop executes its step `S.count c` times, `c` the value of `n`
before the first step.**  Every derivation of a loop reads `n` once, in the
environment before the loop, and has one derivation of the step for each
`k < S.count c`, each of at least one step; so the loop has more than
`S.count c` steps.  (That the C++ loop, which tests `i < n` before each step,
sees the same `n` each time is Rule 3's `n ≠ x` and `n ≠ i` in `Body.Cond`.) -/
theorem loop_steps {P : List (Decl S)} {η : Env S} {i n x : Name} {st : Step S} {v : Value S}
    {d s : Nat} (h : EBodyN P η (.loop i n st x) v d s) :
    ∃ c, η.lookup n = some (.atom c) ∧ S.count c + 1 ≤ s ∧
      ∃ dk sk : Nat → Nat, s = sumBelow sk (S.count c) + 1 ∧ d = maxBelow dk (S.count c) := by
  match h with
  | .E_Loop (c := c) (dk := dk) (sk := sk) hn _ hst _ =>
    have := le_sumBelow (f := sk) (m := S.count c) fun k hk => (hst k hk).steps_pos
    exact ⟨c, hn, by omega, dk, sk, rfl, rfl⟩

/-! ## Each test, with costs -/

/-- Each test has a value `true` or `false`, and no other, and a derivation of
it with costs, among the declarations before it. -/
def ItemsCosted : List (Decl S) → List (Item S) → Prop
  | _, [] => True
  | pre, .decl d :: is => ItemsCosted (pre ++ [d]) is
  | pre, .test t :: is =>
    (∃ c d s, EvalN pre [] t (.atom c) d s ∧ (c = S.tt ∨ c = S.ff) ∧
      ∀ v d' s', EvalN pre [] t v d' s' → v = .atom c) ∧ ItemsCosted pre is

theorem items_costed : ∀ (is : List (Item S)) (pre : List (Decl S)), ItemsBool pre is →
    ItemsCosted pre is
  | [], _, _ => trivial
  | .decl _ :: is, _, h => items_costed is _ h
  | .test _ :: is, pre, h => by
    obtain ⟨⟨c, hv, hc, hu⟩, h⟩ := h
    obtain ⟨d, s, hn⟩ := hv.costed
    exact ⟨⟨c, d, s, hn, hc, fun v _ _ h' => hu v h'.sound⟩, items_costed is pre h⟩

/-- **Each test with costs.**  In an admitted program, each test has exactly
one value, `true` or `false`, and a derivation of it with a call depth and a
number of steps. -/
theorem tests_costed (p : Program S) {R : Ranking p.decls} (had : p.admitted R) :
    ItemsCosted [] p.items :=
  items_costed p.items [] (tests_boolean p had)

/-! ## A bound for a program -/

/-- Each test has a derivation of its value of call depth at most `D` and with
at most `N` steps, among the declarations before it. -/
def ItemsWithin (D N : Nat) : List (Decl S) → List (Item S) → Prop
  | _, [] => True
  | pre, .decl d :: is => ItemsWithin D N (pre ++ [d]) is
  | pre, .test t :: is =>
    (∃ v d s, EvalN pre [] t v d s ∧ d ≤ D ∧ s ≤ N) ∧ ItemsWithin D N pre is

theorem ItemsWithin.mono {D N D' N' : Nat} (hD : D ≤ D') (hN : N ≤ N') :
    ∀ (is : List (Item S)) (pre : List (Decl S)), ItemsWithin D N pre is → ItemsWithin D' N' pre is
  | [], _, _ => trivial
  | .decl _ :: is, _, h => ItemsWithin.mono hD hN is _ h
  | .test _ :: is, pre, h => by
    obtain ⟨⟨v, d, s, hn, hd, hs⟩, h⟩ := h
    exact ⟨⟨v, d, s, hn, Nat.le_trans hd hD, Nat.le_trans hs hN⟩, ItemsWithin.mono hD hN is pre h⟩

theorem items_within : ∀ (is : List (Item S)) (pre : List (Decl S)), ItemsCosted pre is →
    ∃ D N, ItemsWithin D N pre is
  | [], _, _ => ⟨0, 0, trivial⟩
  | .decl _ :: is, _, h => items_within is _ h
  | .test _ :: is, pre, h => by
    obtain ⟨⟨c, d, s, hn, _, _⟩, h⟩ := h
    obtain ⟨D, N, hw⟩ := items_within is pre h
    exact ⟨max d D, max s N, ⟨.atom c, d, s, hn, Nat.le_max_left _ _, Nat.le_max_left _ _⟩,
      ItemsWithin.mono (Nat.le_max_right _ _) (Nat.le_max_right _ _) is pre hw⟩

/-- Every test of `p` has a derivation of its value within call depth `D`
and `N` steps. -/
def Program.WithinBound (p : Program S) (D N : Nat) : Prop := ItemsWithin D N [] p.items

/-- **`bound(p)` is finite.**  In an admitted program there are `D` and `N`
such that every test of the program has a derivation of its value of call
depth at most `D` with at most `N` steps.  Nothing here says
how `D` relates to the program's text: see `nest_depth`. -/
theorem bound_exists (p : Program S) {R : Ranking p.decls} (had : p.admitted R) :
    ∃ D N, p.WithinBound D N :=
  items_within p.items [] (tests_costed p had)

open Classical in
/-- `bound(p)`: a pair `(D, N)` within which every test has a derivation of
its value, where one exists, and `(0, 0)` otherwise.  It is *a* bound, chosen,
and not the least. -/
noncomputable def Program.bound (p : Program S) : Nat × Nat :=
  if h : ∃ D N, p.WithinBound D N then (Classical.choose h, Classical.choose (Classical.choose_spec h))
  else (0, 0)

/-- **Every test has a derivation of its value within `p.bound`** (not
necessarily the one the standard evaluates: `ovl_depths`). -/
theorem within_bound (p : Program S) {R : Ranking p.decls} (had : p.admitted R) :
    p.WithinBound p.bound.1 p.bound.2 := by
  have h := bound_exists p had
  simp only [Program.bound, h, ↓reduceDIte]
  exact Classical.choose_spec (Classical.choose_spec h)

/-! ## The position of a declaration -/

/-- A declaration among the first `k` is the `j`th for some `j < k`. -/
theorem mem_take_idx {D : Decl S} : ∀ {ds : List (Decl S)} {k : Nat}, D ∈ ds.take k →
    ∃ j, j < k ∧ ds[j]? = some D
  | [], _, h => by simp at h
  | _ :: _, 0, h => by simp at h
  | a :: ds, k + 1, h => by
    rw [List.take_succ_cons] at h
    rcases List.mem_cons.1 h with rfl | h
    · exact ⟨0, Nat.succ_pos _, rfl⟩
    · obtain ⟨j, hj, hg⟩ := mem_take_idx h
      exact ⟨j + 1, Nat.succ_lt_succ hj, by simpa using hg⟩

/-- The `j`th declaration is ok among the `j` before it. -/
theorem declsOK_at : ∀ {ds pre : List (Decl S)}, DeclsOK pre ds → ∀ {j : Nat} {D : Decl S},
    ds[j]? = some D → DeclOK (pre ++ ds.take j) D
  | [], _, _, _, _, hg => by simp at hg
  | d :: ds, pre, h, 0, D, hg => by
    simp only [List.getElem?_cons_zero, Option.some.injEq] at hg
    subst hg; simpa using h.1
  | d :: ds, pre, h, j + 1, D, hg => by
    have := declsOK_at h.2 (j := j) (by simpa using hg)
    simpa using this

/-! ## The depth is not bounded by the number of declarations

```cpp
struct E { constexpr unsigned operator()(unsigned x) const { return x; } };
template <typename T>
  requires requires (T f, unsigned x) { { f(x) } -> std::same_as<unsigned>; }
struct W { T t; constexpr unsigned operator()(unsigned x) const { return t(x); } };
static_assert(W<W<E>>{W<E>{E{}}}(1u) == 1u);   // k = 2
```
The call operator of `W<T>` calls the one of `T`.  At `T = W^k<E>` the test
calls `k + 1` call operators, one inside the other, and instantiates `k`
instances of `W`, one inside the other; the program has two declarations
whatever `k`. -/

namespace Listings
open Four

/-- `struct E { unsigned operator()(unsigned x) const { return x; } };` -/
def nestED : Decl S4 := .struct none "E" [] (some ⟨tUint, [val tUint "x"], .ret (var "x")⟩)

/-- `requires (T f, unsigned x) { { f(x) } -> same_as<unsigned>; }` -/
def nestReq : Constr S4 :=
  .requires [val (tv "T") "f", val tUint "x"] [⟨.ocall (tv "T") (var "f") [var "x"], .sameAs, tUint⟩]

/-- `template <typename T> requires … struct W { T t; unsigned operator()(unsigned x) const
{ return t(x); } };` -/
def nestWD : Decl S4 :=
  .struct (some ⟨["T"], [nestReq]⟩) "W" [(tv "T", "t")]
    (some ⟨tUint, [val tUint "x"], .ret (.ocall (tv "T") (var "t") [var "x"])⟩)

/-- `W^k<E>` -/
def wTy : Nat → Ty S4
  | 0 => .str "E"
  | k + 1 => .app "W" [wTy k]

/-- `W^k<E>{…{E{}}}` -/
def wVal : Nat → Expr S4
  | 0 => .agg (.str "E") []
  | k + 1 => .agg (.app "W" [wTy k]) [wVal k]

/-- `static_assert(W^k<E>{…}(1u) == 1u);` -/
def nestTest (k : Nat) : Test S4 := eq (.ocall (wTy k) (wVal k) [u32 1]) (u32 1)

abbrev nestDecls : List (Decl S4) := [nestED, nestWD]

abbrev nestProg (k : Nat) : Program S4 := ⟨[.decl nestED, .decl nestWD, .test (nestTest k)]⟩

/-- The constraint of `W` at `W^k<E>`, entailed, and a call of an object of
type `W^k<E>` typed at `unsigned`. -/
theorem nest_call_typed : ∀ (k : Nat) (Γ : Ctx S4) (e a : Expr S4),
    Typed nestDecls [] Γ e (wTy k) → Typed nestDecls [] Γ a tUint →
    Typed nestDecls [] Γ (.ocall (wTy k) e [a]) tUint
  | 0, _, _, _, he, ha =>
    Typed.T_Obj (fs := []) (ps := [val tUint "x"]) (B := .ret (var "x")) he (List.Mem.head _)
      (.cons ha .nil)
  | k + 1, _, _, _, he, ha =>
    Typed.T_ObjUse (σs := [wTy k]) he (List.Mem.tail _ (List.Mem.head _)) rfl
      (.cons (.Q_Req (.cons (nest_call_typed k _ (var "f") (var "x") (.T_Var rfl) (.T_Var rfl))
        .nil)) .nil)
      (.cons ha .nil) rfl

theorem nest_ent (k : Nat) :
    EntAll nestDecls [] ([nestReq].map (Constr.subst (TSubst.mk ["T"] [wTy k]))) :=
  .cons (.Q_Req (.cons (nest_call_typed k _ (var "f") (var "x") (.T_Var rfl) (.T_Var rfl)) .nil))
    .nil

/-- `W^k<E>` is a formed type. -/
theorem wTy_ok : ∀ k : Nat, TyOK nestDecls [] (wTy k)
  | 0 => TyOK.str (List.Mem.head _)
  | k + 1 => TyOK.app (List.Mem.tail _ (List.Mem.head _)) rfl (fa_cons (wTy_ok k) fa_nil)

theorem nest_val_typed : ∀ (k : Nat) (Γ : Ctx S4), Typed nestDecls [] Γ (wVal k) (wTy k)
  | 0, _ => Typed.T_Agg (by mem) .nil
  | k + 1, Γ => Typed.T_AggUse (List.Mem.tail _ (List.Mem.head _)) rfl
      (fa_cons ⟨[], wTy_ok k⟩ fa_nil) (nest_ent k)
      (.cons (nest_val_typed k Γ) .nil)

/-- The body of `W`'s call operator, by T-Req under its constraint. -/
theorem nestW_body_req :
    Typed [nestED] [nestReq] (ctx [val tUint "x"] ++ fieldCtx [(tv "T", "t")])
      (.ocall (tv "T") (var "t") [var "x"]) tUint :=
  Typed.T_Req (ps := [val (tv "T") "f", val tUint "x"])
    (rs := [⟨.ocall (tv "T") (var "f") [var "x"], .sameAs, tUint⟩]) (es := [var "t", var "x"])
    (Names.here (List.Mem.head _)) (List.Mem.head _) (by ft) rfl

theorem nest_ok (k : Nat) : (nestProg k).ok := by
  items
  · ft
  · have := nestW_body_req; ft
  · unfold TestOK
    exact Typed.T_Op rfl (nest_call_typed k [] _ _ (nest_val_typed k []) (by ft)) (by ft)

theorem nest_val_guarded : ∀ k : Nat, (wVal k).Guarded []
  | 0 => by simp [wVal, Expr.Guarded, Expr.GuardedL]
  | k + 1 => by simpa [wVal, Expr.Guarded, Expr.GuardedL] using nest_val_guarded k

theorem nest_val_sat : ∀ k : Nat, (wVal k).Sat nestDecls
  | 0 => by simp [wVal, Expr.Sat, Expr.SatL]
  | k + 1 => by simpa [wVal, Expr.Sat, Expr.SatL] using nest_val_sat k

theorem nest_unique : Unique3 nestDecls := by
  constructor
  · intro h h' O fs fs' c c' h1 h2
    simp only [nestDecls, List.mem_cons, List.not_mem_nil, or_false, nestED, nestWD,
      Decl.struct.injEq] at h1 h2
    rcases h1 with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ <;>
      rcases h2 with ⟨h2, h2', rfl, rfl⟩ | ⟨h2, h2', rfl, rfl⟩ <;> simp_all
  · intro αs αs' C Qs Qs' h1
    simp [nestED, nestWD] at h1

/-- No function is declared, so clause 2b holds vacuously. -/
theorem nest_coherent : Coherent nestDecls := by
  intro f ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ hp
  rcases hp with ⟨τ, hm, _⟩ | ⟨h, τ₀, ps₀, B₀, σs, τ, hm, _, _⟩ <;> simp [nestED, nestWD] at hm

/-- No function is declared: no call has a viable candidate. -/
theorem oneBest_nest (k : Nat) : OneBest (funFirst (nestProg k).decls) := by
  rintro _ _ ⟨⟨d, σs⟩, hm, ⟨_, _, _, rfl, _⟩ | ⟨_, _, _, _, rfl, _⟩⟩ <;>
    simp [Program.decls, Item.decls, nestED, nestWD] at hm

theorem oneType_nest : OneType nestDecls := by
  intro f ts τ₁ τ₂ h1 _
  rcases h1 with ⟨_, _, hm, _⟩ | ⟨_, _, _, _, _, _, hm, _⟩ <;> simp [nestED, nestWD] at hm

/-- The constraint of `W` names only its `requires`, whose one requirement
`f(x)` is at an object of a type parameter, which no call operator types. -/
theorem oneReq_nest : ∀ d ∈ nestDecls, ∀ h, d.header = some h → OneReq nestDecls h.reqs := by
  intro d hd h hh
  simp only [nestDecls, List.mem_cons, List.not_mem_nil, or_false] at hd
  rcases hd with rfl | rfl <;> simp [Decl.header, nestED, nestWD] at hh
  subst hh
  have key : ∀ {ps : List (Param S4)} {rs : List (Req S4)},
      Names nestDecls [nestReq] (.requires ps rs) →
      ps = [val (tv "T") "f", val tUint "x"] ∧
        rs = [⟨.ocall (tv "T") (var "f") [var "x"], .sameAs, tUint⟩] := fun hn => by
    have := names_closed (L := [nestReq]) (fun Q hQ => hQ) (fun hL _ _ => by simp [nestReq] at hL) hn
    simpa [nestReq] using this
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
  · intro ps rs σ a es τ τ' ts hn hr _ hR
    obtain ⟨rfl, rfl⟩ := key hn
    simp at hr
    obtain ⟨⟨rfl, -⟩, -⟩ := hr
    rcases hR with ⟨_, _, _, _, h, _⟩ | ⟨_, _, _, _, _, _, _, _, h, _⟩ <;> cases h

/-- `nestProg k` is admitted, at the ranking `funFirst`. -/
theorem nest_admitted (k : Nat) : (nestProg k).admitted (funFirst (nestProg k).decls) := by
  refine ⟨nest_ok k, ?_, ?_, ?_, ?_, ?_, ?_, noSelf_of_check rfl, nest_unique,
    oneBest_nest k, oneType_nest, oneReq_nest, nest_coherent,
    coherentSq_of_shape (oneShape_of_check rfl)⟩
  · simp [Program.decls, Item.decls, Decl.Cond, Body.Cond, Expr.Guarded, Expr.GuardedL, nestED,
      nestWD]
  · simp only [Item.tests]
    refine fa_cons ?_ fa_nil
    simpa [nestTest, Expr.Guarded, Expr.GuardedL] using nest_val_guarded k
  · simp [Program.decls, Item.decls, Decl.Fresh, Body.Fresh, nestED, nestWD]
  · simp only [ItemsSat, List.nil_append, List.cons_append]
    refine ⟨by simp [Decl.Sat, Body.Sat, Expr.Sat, nestED], by
      simp [Decl.Sat, Body.Sat, Expr.Sat, Expr.SatL, nestWD], ?_, trivial⟩
    simpa [nestTest, Expr.Sat, Expr.SatL] using nest_val_sat k
  · simp [Program.decls, Item.decls, Decl.Deducible, nestED, nestWD]
  · simp [ItemsReq, Decl.reqCalls, Constr.reqCalls, Decl.fname, nestED, nestWD, nestReq]

theorem nestW_inst (k : Nat) :
    nestWD.inst [wTy k] = some (.struct none "W" [(wTy k, "t")]
      (some ⟨tUint, [val tUint "x"], .ret (.ocall (wTy k) (var "t") [var "x"])⟩)) := rfl

/-- **Every** derivation of a call of an object of type `W^k<E>` has call
depth at least `k + 1`. -/
theorem nest_call_depth : ∀ (k : Nat) {η : Env S4} {e : Expr S4} {es : List (Expr S4)}
    {v : Value S4} {d s : Nat}, EvalN nestDecls η (.ocall (wTy k) e es) v d s → k + 1 ≤ d
  | 0, _, _, _, _, _, _, h => by
    cases h with
    | E_Obj _ _ _ _ => omega
  | k + 1, _, _, _, _, _, _, h => by
    cases h with
    | @E_ObjUse _ _ _ _ _ _ hd fs₀ c₀ fs τ ps B _ _ de se da sa db sb _ hm hi _ hb =>
      have hW : Decl.struct (some hd) "W" fs₀ c₀ = nestWD := by
        simp only [nestDecls, List.mem_cons, List.not_mem_nil, or_false] at hm
        rcases hm with hm | hm
        · simp [nestED] at hm
        · exact hm
      rw [hW, nestW_inst] at hi
      simp only [Option.some.injEq, Decl.struct.injEq, Option.some.injEq, CallOp.mk.injEq,
        true_and] at hi
      obtain ⟨_, _, _, rfl⟩ := hi
      cases hb with
      | E_Return he =>
        have := nest_call_depth k he
        omega

/-- **The call depth is not bounded by the number of declarations.**  For
each `k`, the program `nestProg k` is admitted and has two declarations;
its test has a value, `true` or `false`, and every derivation of any value of it has call depth at least
`k + 1`. -/
theorem nest_depth (k : Nat) :
    (nestProg k).admitted (funFirst (nestProg k).decls) ∧ (nestProg k).decls.length = 2 ∧
      (∃ c d s, EvalN (nestProg k).decls [] (nestTest k) (.atom c) d s) ∧
      ∀ v d s, EvalN (nestProg k).decls [] (nestTest k) v d s → k + 1 ≤ d := by
  refine ⟨nest_admitted k, rfl, ?_, ?_⟩
  · obtain ⟨⟨c, d, s, h, _⟩, _⟩ := tests_costed (nestProg k) (nest_admitted k)
    exact ⟨c, d, s, h⟩
  · intro v d s h
    cases h with
    | E_Op h1 _ _ =>
      have := nest_call_depth k h1
      omega

/-! ## The derivation through the best function is not the shortest

```cpp
constexpr unsigned h(unsigned x) { return x; }
constexpr unsigned k(unsigned x) { return h(x); }
constexpr unsigned f(unsigned x) { return k(x); }
template <typename T> requires requires (T a) { { h(a) } -> std::same_as<T>; }
constexpr T f(T x) { return h(x); }
static_assert(f(1u) == 1u);
```
C++ calls the function `f` ([over.match.best.general]/2.4: a function
that is no template is preferred), which calls `k`, which calls `h`: call
depth `3`.  E-Call and E-Use may each be taken: through the instance of the
template, which calls `h`, the rules derive the value of the test at call
depth `2`, smaller than that of every derivation through the function that
the standard selects.  The program is admitted (`ovl_admitted`). -/

def ovlHD : Decl S4 := .func none tUint "h" [val tUint "x"] (.ret (var "x"))
def ovlKD : Decl S4 := .func none tUint "k" [val tUint "x"] (.ret (.call "h" [tUint] [var "x"]))
def ovlFD : Decl S4 := .func none tUint "f" [val tUint "x"] (.ret (.call "k" [tUint] [var "x"]))
def ovlReq : Constr S4 :=
  .requires [val (tv "T") "a"] [⟨.call "h" [tv "T"] [var "a"], .sameAs, tv "T"⟩]
def ovlGD : Decl S4 :=
  .func (some ⟨["T"], [ovlReq]⟩) (tv "T") "f" [val (tv "T") "x"] (.ret (.call "h" [tv "T"] [var "x"]))
def ovlTest : Test S4 := eq (.call "f" [tUint] [u32 1]) (u32 1)
abbrev ovlDecls : List (Decl S4) := [ovlHD, ovlKD, ovlFD, ovlGD]
abbrev ovlProg : Program S4 := ⟨[.decl ovlHD, .decl ovlKD, .decl ovlFD, .decl ovlGD, .test ovlTest]⟩

theorem ovlG_body_req :
    Typed [ovlHD, ovlKD, ovlFD] [ovlReq] (ctx [val (tv "T") "x"]) (.call "h" [tv "T"] [var "x"])
      (tv "T") :=
  Typed.T_Req (ps := [val (tv "T") "a"]) (rs := [⟨.call "h" [tv "T"] [var "a"], .sameAs, tv "T"⟩])
    (es := [var "x"]) (Names.here (List.Mem.head _)) (List.Mem.head _) (by ft) rfl

theorem ovl_ok : ovlProg.ok := by
  items
  · ft
  · ft
  · ft
  · have := ovlG_body_req; ft
  · unfold TestOK; ft

theorem ovl_unique : Unique3 ovlDecls :=
  ⟨fun h1 => by simp [ovlHD, ovlKD, ovlFD, ovlGD] at h1,
    fun h1 => by simp [ovlHD, ovlKD, ovlFD, ovlGD] at h1⟩

/-- The bodies a call can reach: `return x;` and `return k(x);` at
`unsigned`, or `return h(x);` at some `σ` (the function `k`, or the instance
of the template at `σ`). -/
theorem ovl_picks {f : Name} {ts : List (Ty S4)} {ps : List (Param S4)} {B : Body S4}
    (hp : Picks ovlDecls f ts ps B) :
    (ps = [val tUint "x"] ∧ (B = .ret (var "x") ∨ B = .ret (.call "k" [tUint] [var "x"]))) ∨
      ∃ σ, ps = [val σ "x"] ∧ B = .ret (.call "h" [σ] [var "x"]) := by
  rcases hp with ⟨τ, hm, _⟩ | ⟨h, τ₀, ps₀, B₀, σs, τ, hm, hi, _⟩
  · simp only [ovlDecls, List.mem_cons, List.not_mem_nil, or_false, ovlHD, ovlKD, ovlFD, ovlGD,
      Decl.func.injEq] at hm
    rcases hm with ⟨_, _, _, rfl, rfl⟩ | ⟨_, _, _, rfl, rfl⟩ | ⟨_, _, _, rfl, rfl⟩ | h
    · exact .inl ⟨rfl, .inl rfl⟩
    · exact .inr ⟨tUint, rfl, rfl⟩
    · exact .inl ⟨rfl, .inr rfl⟩
    · exact absurd h (by simp)
  · simp only [ovlDecls, List.mem_cons, List.not_mem_nil, or_false, ovlHD, ovlKD, ovlFD, ovlGD,
      Decl.func.injEq] at hm
    rcases hm with h | h | h | ⟨h1, rfl, rfl, rfl, rfl⟩
    · exact absurd h (by simp)
    · exact absurd h (by simp)
    · exact absurd h (by simp)
    · simp only [Option.some.injEq] at h1
      subst h1
      match σs, hi with
      | [σ], hi =>
        simp only [Decl.inst, Decl.subst, List.length_singleton, ite_true, Option.some.injEq,
          Decl.func.injEq] at hi
        obtain ⟨_, _, _, rfl, rfl⟩ := hi
        exact .inr ⟨σ, rfl, rfl⟩
      | [], hi => simp [Decl.inst] at hi
      | _ :: _ :: _, hi => simp [Decl.inst] at hi

theorem ovl_lookup {σ : Ty S4} {vs : List (Value S4)} {v : Value S4}
    (h : (bindParams [val σ "x"] vs).lookup "x" = some v) : vs = v :: vs.tail := by
  match vs, h with
  | w :: _, h =>
    simp [bindParams] at h
    subst h; rfl

/-- The argument `x` of a call evaluates to the first of the values. -/
theorem ovl_arg {σ : Ty S4} {vs ws : List (Value S4)}
    (h : EArgs ovlDecls (bindParams [val σ "x"] vs) [var "x"] ws) :
    ∃ w, ws = [w] ∧ vs = w :: vs.tail := by
  cases h with
  | cons ha0 han =>
    cases han
    cases ha0 with
    | E_Var hl => exact ⟨_, rfl, ovl_lookup hl⟩

/-- A call of `h` at `x` gives the first of the values. -/
theorem ovl_call_h {σ σ' : Ty S4} {vs : List (Value S4)} {v : Value S4}
    (h : Eval ovlDecls (bindParams [val σ "x"] vs) (.call "h" [σ'] [var "x"]) v) :
    vs = v :: vs.tail := by
  cases h with
  | E_Call hm _ ha hb =>
    simp only [ovlDecls, List.mem_cons, List.not_mem_nil, or_false, ovlHD, ovlKD, ovlFD, ovlGD,
      Decl.func.injEq] at hm
    rcases hm with ⟨_, _, _, rfl, rfl⟩ | h | h | h
    · obtain ⟨w, rfl, hw⟩ := ovl_arg ha
      cases hb with
      | E_Return hb' =>
        cases hb' with
        | E_Var hl' =>
          simp [bindParams] at hl'
          subst hl'
          exact hw
    all_goals exact absurd h (by simp)
  | E_Use hm _ _ _ _ =>
    simp only [ovlDecls, List.mem_cons, List.not_mem_nil, or_false, ovlHD, ovlKD, ovlFD, ovlGD,
      Decl.func.injEq] at hm
    rcases hm with h | h | h | h <;> exact absurd h (by simp)

/-- A call of `k` at `x` gives the first of the values. -/
theorem ovl_call_k {σ σ' : Ty S4} {vs : List (Value S4)} {v : Value S4}
    (h : Eval ovlDecls (bindParams [val σ "x"] vs) (.call "k" [σ'] [var "x"]) v) :
    vs = v :: vs.tail := by
  cases h with
  | E_Call hm _ ha hb =>
    simp only [ovlDecls, List.mem_cons, List.not_mem_nil, or_false, ovlHD, ovlKD, ovlFD, ovlGD,
      Decl.func.injEq] at hm
    rcases hm with h | ⟨_, _, _, rfl, rfl⟩ | h | h
    · exact absurd h (by simp)
    · obtain ⟨w, rfl, hw⟩ := ovl_arg ha
      cases hb with
      | E_Return hb' =>
        have e := ovl_call_h hb'
        simp only [List.tail_cons, List.cons.injEq, and_true] at e
        subst e
        exact hw
    · exact absurd h (by simp)
    · exact absurd h (by simp)
  | E_Use hm _ _ _ _ =>
    simp only [ovlDecls, List.mem_cons, List.not_mem_nil, or_false, ovlHD, ovlKD, ovlFD, ovlGD,
      Decl.func.injEq] at hm
    rcases hm with h | h | h | h <;> exact absurd h (by simp)

/-- At values `vs`, every body reached gives the first of them. -/
theorem ovl_body_val {σ : Ty S4} {vs : List (Value S4)} {B : Body S4} {v : Value S4}
    (hB : B = .ret (var "x") ∨ B = .ret (.call "h" [σ] [var "x"]) ∨
      B = .ret (.call "k" [tUint] [var "x"]))
    (h : EBody ovlDecls (bindParams [val σ "x"] vs) B v) : vs = v :: vs.tail := by
  rcases hB with rfl | rfl | rfl
  · cases h with
    | E_Return he =>
      cases he with
      | E_Var hl => exact ovl_lookup hl
  · cases h with
    | E_Return he => exact ovl_call_h he
  · cases h with
    | E_Return he => exact ovl_call_k he

theorem ovl_coherent : Coherent ovlDecls := by
  intro f ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ hp₁ hp₂ _ _ hb₁ hb₂
  have key : ∀ {ps : List (Param S4)} {B : Body S4} {w : Value S4}, Picks ovlDecls f ts ps B →
      EBody ovlDecls (bindParams ps vs) B w → vs = w :: vs.tail := by
    intro ps B w hp hb
    rcases ovl_picks hp with ⟨rfl, rfl | rfl⟩ | ⟨σ, rfl, rfl⟩
    · exact ovl_body_val (σ := tUint) (.inl rfl) hb
    · exact ovl_body_val (σ := tUint) (.inr (.inr rfl)) hb
    · exact ovl_body_val (.inr (.inl rfl)) hb
  have e₁ := key hp₁ hb₁
  have e₂ := key hp₂ hb₂
  rw [e₁] at e₂
  exact (List.cons.inj e₂).1

/-- Each definition of the program returns the type of its one parameter. -/
theorem returns_ovl {f : Name} {ts : List (Ty S4)} {τ : Ty S4} (h : Returns ovlDecls f ts τ) :
    ts = [τ] := by
  rcases h with ⟨ps, B, hm, rfl⟩ | ⟨αs, Qs, τ₀, ps, B, σs, hm, hl, rfl, rfl⟩
  · simp [ovlHD, ovlKD, ovlFD, ovlGD] at hm
    rcases hm with ⟨rfl, -, rfl, -⟩ | ⟨rfl, -, rfl, -⟩ | ⟨rfl, -, rfl, -⟩ <;> rfl
  · simp [ovlHD, ovlKD, ovlFD, ovlGD] at hm
    obtain ⟨⟨rfl, rfl⟩, rfl, -, rfl, -⟩ := hm
    match σs, hl with
    | [σ], _ => simp [Ty.subst, TSubst.mk, List.lookup]

theorem oneType_ovl : OneType ovlDecls := fun h1 h2 => by
  have := (returns_ovl h1).symm.trans (returns_ovl h2)
  simpa using this

/-- The constraint of the template `f` names only `ovlReq`, whose call `h(a)`
at `T` no definition of `h` accepts. -/
theorem oneReq_ovl : ∀ d ∈ ovlDecls, ∀ h, d.header = some h → OneReq ovlDecls h.reqs := by
  intro d hd h hh
  simp only [ovlDecls, List.mem_cons, List.not_mem_nil, or_false] at hd
  rcases hd with rfl | rfl | rfl | rfl <;> simp [Decl.header, ovlHD, ovlKD, ovlFD, ovlGD] at hh
  subst hh
  have key : ∀ {ps : List (Param S4)} {rs : List (Req S4)},
      Names ovlDecls [ovlReq] (.requires ps rs) →
      ps = [val (tv "T") "a"] ∧ rs = [⟨.call "h" [tv "T"] [var "a"], .sameAs, tv "T"⟩] :=
    fun hn => by
      have := names_closed (L := [ovlReq]) (fun Q hQ => hQ) (fun hL _ _ => by simp [ovlReq] at hL) hn
      simpa [ovlReq] using this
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
  · intro ps rs f ts es τ τ' hn hr hR
    obtain ⟨rfl, rfl⟩ := key hn
    simp at hr
    obtain ⟨⟨rfl, rfl, -⟩, rfl⟩ := hr
    simpa using returns_ovl hR
  · intro ps rs σ a es τ τ' ts hn hr _ _
    obtain ⟨rfl, rfl⟩ := key hn
    simp at hr

theorem viable_ovl {f : Name} {ts : List (Ty S4)} {c : Cand S4} (h : Viable ovlDecls f ts c) :
    (c = (ovlHD, []) ∧ f = "h") ∨ (c = (ovlKD, []) ∧ f = "k") ∨ (c = (ovlFD, []) ∧ f = "f") ∨
    (∃ σ, c = (ovlGD, [σ]) ∧ f = "f" ∧ ts = [σ]) := by
  obtain ⟨d, σs⟩ := c
  obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, _⟩ | ⟨hd, τ, ps, B, rfl, hl, -, hts⟩⟩ := h
  · simp [ovlHD, ovlKD, ovlFD, ovlGD] at hm
    rcases hm with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩
    · exact .inl ⟨rfl, rfl⟩
    · exact .inr (.inl ⟨rfl, rfl⟩)
    · exact .inr (.inr (.inl ⟨rfl, rfl⟩))
  · simp [ovlHD, ovlKD, ovlFD, ovlGD] at hm
    obtain ⟨rfl, rfl, rfl, rfl, rfl⟩ := hm
    match σs, hl with
    | [σ], _ =>
      refine .inr (.inr (.inr ⟨σ, rfl, rfl, ?_⟩))
      subst hts; simp [Ty.subst, TSubst.mk, List.lookup, Param.subst]

/-- At a call `f(1u)` the function `f` and the instance of the template are
viable; `funFirst` puts the function first. -/
theorem oneBest_ovl : OneBest (funFirst ovlProg.decls) := by
  refine oneBest_funFirst (fun h1 h2 hn1 hn2 => ?_) (fun h1 h2 hn1 hn2 => ?_)
  · rcases viable_ovl h1 with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨σ, rfl, rfl, rfl⟩ <;>
      rcases viable_ovl h2 with ⟨rfl, he⟩ | ⟨rfl, he⟩ | ⟨rfl, he⟩ | ⟨σ', rfl, he, hts⟩ <;>
      first | rfl | exact absurd he (by decide) | simp [Decl.header, ovlGD] at hn1 hn2
  · rcases viable_ovl h1 with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨σ, rfl, rfl, rfl⟩ <;>
      rcases viable_ovl h2 with ⟨rfl, he⟩ | ⟨rfl, he⟩ | ⟨rfl, he⟩ | ⟨σ', rfl, he, hts⟩ <;>
      first
        | (simp at hts; subst hts; rfl)
        | simp [Decl.header, ovlHD, ovlKD, ovlFD] at hn1 hn2

/-- The definitions of `ovlDecls`: `h`, `k` and `f` at `unsigned`, and the
instance of the template `f` at `σ`. -/
theorem ovl_defines {f : Name} {θ : TSubst S4} {ps : List (Param S4)} {τ : Ty S4} {B : Body S4}
    (h : Defines ovlDecls f θ ps τ B) :
    (θ = [] ∧ ps = [val tUint "x"] ∧ τ = tUint) ∨
      ∃ σ, θ = TSubst.mk ["T"] [σ] ∧ ps = [val (tv "T") "x"] ∧ τ = σ ∧
        B = .ret (.call "h" [σ] [var "x"]) := by
  rcases h with ⟨hm, rfl⟩ | ⟨αs, Qs, τ₀, B₀, σs, hm, hl, rfl, rfl, rfl⟩
  · simp [ovlHD, ovlKD, ovlFD, ovlGD] at hm
    rcases hm with ⟨rfl, -, rfl, -⟩ | ⟨rfl, -, rfl, -⟩ | ⟨rfl, -, rfl, -⟩ <;>
      exact .inl ⟨rfl, rfl, rfl⟩
  · simp [ovlHD, ovlKD, ovlFD, ovlGD] at hm
    obtain ⟨⟨rfl, rfl⟩, rfl, -, rfl, rfl⟩ := hm
    match σs, hl with
    | [σ], _ =>
      exact .inr ⟨σ, rfl, rfl, by simp [Ty.subst, TSubst.mk],
        by simp [Body.subst, Expr.subst, Expr.substL, Ty.subst, Ty.substL, TSubst.mk]⟩

/-- The instance of the template `f` at a type other than `unsigned` has no
value: `h` is declared at `unsigned` only. -/
theorem ovl_none {σ : Ty S4} (hσ : σ ≠ tUint) {η : Env S4} {v : Value S4} :
    ¬ EBody ovlDecls η (.ret (.call "h" [σ] [var "x"])) v := by
  intro hb
  cases hb with
  | E_Return he =>
    cases he with
    | E_Call hm hts _ _ =>
      simp [ovlHD, ovlKD, ovlFD, ovlGD] at hm
      obtain ⟨-, rfl, -⟩ := hm
      simp at hts
      exact hσ hts
    | E_Use hm _ _ _ _ => simp [ovlHD, ovlKD, ovlFD, ovlGD] at hm

/-- The instance of the template `f` at an atom whose argument converts to
`unsigned` (`int`, whose literal does, and `bool`, whose value does) is
related to the function `f` at `unsigned`; the instance has no value there
(`ovl_none`), so the square asks nothing of values. -/
theorem ovl_sq : CoherentSq ovlDecls := by
  intro f θ₁ ps₁ τ₁ B₁ θ₂ ps₂ τ₂ B₂ h1 h2 hr hne
  rcases ovl_defines h1 with ⟨rfl, rfl, rfl⟩ | ⟨σ, rfl, rfl, rfl, rfl⟩ <;>
    rcases ovl_defines h2 with ⟨rfl, rfl, rfl⟩ | ⟨σ', rfl, rfl, rfl, rfl⟩ <;>
    cases hr with
    | cons h hs =>
      cases hs
      rcases h with h | ⟨a, b, ha, hb, hc⟩
      · exact absurd (by simp only [List.map, h]) hne
      · simp only [tv, Ty.subst, TSubst.mk, List.zip, List.zipWith, List.lookup,
          beq_self_eq_true, Option.getD_some, Ty.atom.injEq, reduceCtorEq] at ha hb
        all_goals first
          | exact absurd rfl hne
          | (subst ha hb
             by_cases e : a = .uint
             · subst e; exact absurd rfl hne
             · refine ⟨.inr ⟨a, .uint, rfl, rfl, hc.integral.1, hc.integral.2, ?_⟩,
                 fun _ _ hb _ => (ovl_none (fun h => e (Ty.atom.inj h)) hb).elim⟩
               rcases hc with ⟨rfl, -, -⟩ | hw
               · exact Four.inj_of_width rfl rfl (by decide)
               · exact S4.convInj_of_rep hw.1 hw.2.1 hw.2.2)

/-- `ovlProg` is admitted, at the ranking `funFirst`, which picks the function `f`. -/
theorem ovl_admitted : ovlProg.admitted (funFirst ovlProg.decls) := by
  refine ⟨ovl_ok, ?_, ?_, ?_, ?_, ?_, ?_, noSelf_of_check rfl, ovl_unique,
    oneBest_ovl, oneType_ovl, oneReq_ovl, ovl_coherent, ovl_sq⟩
  · simp [Program.decls, Item.decls, Decl.Cond, Body.Cond, Expr.Guarded, Expr.GuardedL, ovlHD,
      ovlKD, ovlFD, ovlGD]
  · simp [Item.tests, ovlTest, Expr.Guarded, Expr.GuardedL]
  · simp [Program.decls, Item.decls, Decl.Fresh, Body.Fresh, ovlHD, ovlKD, ovlFD, ovlGD]
  · simp [ItemsSat, Decl.Sat, Body.Sat, Expr.Sat, Expr.SatL, ovlHD, ovlKD, ovlFD, ovlGD, ovlTest]
  · simp [Program.decls, Item.decls, Decl.Deducible, ovlHD, ovlKD, ovlFD, ovlGD, Ty.Occurs]
  · simp [ItemsReq, Decl.reqCalls, Constr.reqCalls, Decl.fname, ovlHD, ovlKD, ovlFD, ovlGD, ovlReq]

/-- At `funFirst`, as in the standard, the function `f` is the best viable
candidate of the call `f(1u)`. -/
theorem ovl_best : (funFirst ovlProg.decls).Best "f" [tUint] (ovlFD, []) := by
  refine ⟨⟨List.Mem.tail _ (List.Mem.tail _ (List.Mem.head _)),
    .inl ⟨tUint, [val tUint "x"], _, rfl, rfl, rfl⟩⟩, fun c' hc' hne => ?_⟩
  rcases viable_ovl hc' with ⟨rfl, he⟩ | ⟨rfl, he⟩ | ⟨rfl, -⟩ | ⟨σ, rfl, -, -⟩
  · exact absurd he (by decide)
  · exact absurd he (by decide)
  · exact absurd rfl hne
  · exact ⟨⟨tUint, "f", _, _, rfl⟩, ⟨_, _, "f", _, _, rfl⟩⟩

/-- A call has call depth at least `1`. -/
theorem EvalN.call_depth_pos {P : List (Decl S)} {η : Env S} {f : Name} {ts : List (Ty S)}
    {es : List (Expr S)} {v : Value S} {d s : Nat} (h : EvalN P η (.call f ts es) v d s) : 1 ≤ d := by
  cases h <;> omega

/-- At any values, every derivation of the body of the function `f`,
`return k(x);`, has call depth at least `2`: it calls `k`, which calls `h`. -/
theorem ovlF_body_depth {vs : List (Value S4)} {v : Value S4} {d s : Nat}
    (h : EBodyN ovlDecls (bindParams [val tUint "x"] vs) (.ret (.call "k" [tUint] [var "x"])) v d s) :
    2 ≤ d := by
  cases h with
  | E_Return he =>
    cases he with
    | E_Call hm _ _ hb =>
      simp only [ovlDecls, List.mem_cons, List.not_mem_nil, or_false, ovlHD, ovlKD, ovlFD, ovlGD,
        Decl.func.injEq] at hm
      rcases hm with h | ⟨_, _, _, rfl, rfl⟩ | h | h
      · exact absurd h (by simp)
      · cases hb with
        | E_Return hh =>
          have := EvalN.call_depth_pos hh
          omega
      · exact absurd h (by simp)
      · exact absurd h (by simp)
    | E_Use hm _ _ _ _ =>
      simp only [ovlDecls, List.mem_cons, List.not_mem_nil, or_false, ovlHD, ovlKD, ovlFD, ovlGD,
        Decl.func.injEq] at hm
      rcases hm with h | h | h | h <;> exact absurd h (by simp)

/-- **The derivation through the best function is not the shortest.**  The
program is admitted; at the call `f(1u)` of its test the function `f` is the
best viable candidate (`funFirst`, as the standard); every derivation of its
body has call depth at least `2`, so every derivation of the call by E-Call
at that function has call depth at least `3`; and the test has a derivation
of `true` of call depth `2`, by E-Use at the instance of the template, which
the standard does not call.  So a pair `(D, N)` within which each test has
*some* derivation of its value bounds a derivation that the standard need not
evaluate. -/
theorem ovl_depths :
    ovlProg.admitted (funFirst ovlProg.decls) ∧
      (funFirst ovlProg.decls).Best "f" [tUint] (ovlFD, []) ∧
      (∀ vs v d s, EBodyN ovlProg.decls (bindParams [val tUint "x"] vs)
        (.ret (.call "k" [tUint] [var "x"])) v d s → 2 ≤ d) ∧
      (∃ s, EvalN ovlProg.decls [] ovlTest (.atom S4.tt) 2 s) := by
  refine ⟨ovl_admitted, ovl_best, fun _ _ _ _ h => ovlF_body_depth h, ?_⟩
  exact ⟨_, EvalN.E_Op (EvalN.E_Use (σs := [tUint]) (τ := tUint) (ps := [val tUint "x"])
      (B' := .ret (.call "h" [tUint] [var "x"]))
      (List.Mem.tail _ (List.Mem.tail _ (List.Mem.tail _ (List.Mem.head _)))) rfl rfl
      (.cons .E_Const .nil)
      (.E_Return (EvalN.E_Call (τ := tUint) (ps := [val tUint "x"]) (B := .ret (var "x"))
        (List.Mem.head _) rfl (.cons (.E_Var rfl) .nil) (.E_Return (.E_Var rfl)))))
      .E_Const (by decide)⟩

end Listings

end Jlt.Featherweight
