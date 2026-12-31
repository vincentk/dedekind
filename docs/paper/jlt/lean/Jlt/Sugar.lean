import Jlt.Agreement

/-!
# Sugar: a rewriting that ends at one fixed point, and one reading

The generic part (language-free): a rewriting
whose steps lower a count at one place and change it only at earlier places
ends, at one fixed point (`Steps.fixed_point`); a program to which no step
applies is its own fixed point (`Steps.fix_kernel`), the fixed point is
idempotent (`Steps.fix_idem`), and what no step changes the fixed point keeps
(`Steps.fix_keeps`).

One reading on the calculus of `Jlt.Featherweight`, as the example: the
branching body `if (c) return a; else return b;` read as
`return c ? a : b;`, in every function and call operator (`Body.unbranch`).
Proved of it: no branching body is left (`unbranch_clean`, condition (b) of
the paper's conditions on a list of readings, `app:readings`); the program is
read declaration by declaration (`unbranch_local`); a body has the same values as its
reading (`body_unbranch`); every expression has the same values among the
read declarations (`eval_unbranch`); the tests of the read program hold
where those of the program hold (`holds_unbranch`); and so, by
`tests_agreement`, if the read program is admitted (a hypothesis here, not
proved), the image of every test in the read program
evaluates to the value the test has in the program (`sugar_agreement`:
the reading keeps every value, as Definition (Adequate list),
`def:adequatereading`, asks of a pass).  The steps of `Steps` for this
reading are `unbranchSteps`; their fixed point does not branch
(`unbranch_fix_clean`).
-/

set_option autoImplicit false

namespace Jlt.Featherweight

/-! ## A rewriting that ends -/

def Less (n : Nat) (c' c : Nat → Nat) : Prop := ∃ k, k < n ∧ c' k < c k ∧ ∀ j, k < j → c' j = c j

theorem less_wf : ∀ n, ∀ c, Acc (Less n) c := by
  intro n
  induction n with
  | zero => intro c; exact ⟨_, fun _ ⟨_, h, _⟩ => absurd h (Nat.not_lt_zero _)⟩
  | succ n ih =>
    have key : ∀ m c, c n = m → Acc (Less (n + 1)) c := by
      intro m
      induction m using Nat.strongRecOn with
      | ind m ihm =>
        intro c
        induction ih c with
        | intro c _ ihc =>
          intro hm
          refine ⟨_, fun c' ⟨k, hk, hlt, hj⟩ => ?_⟩
          rcases Nat.lt_succ_iff_lt_or_eq.mp hk with h | h
          · exact ihc c' ⟨k, h, hlt, hj⟩ ((hj n h).trans hm)
          · subst h; exact ihm _ (hm ▸ hlt) c' rfl
    exact fun c => key _ c rfl

/-- A step of reading: a function, or `none` where no reading applies; the
number of forms at each of `n` places; a step lowers the number at one place
and changes it only at earlier ones. -/
structure Steps (P : Type) where
  step : P → Option P
  n : Nat
  count : P → Nat → Nat
  less : ∀ p q, step p = some q → Less n (count q) (count p)

section Generic
variable {P : Type}

inductive Steps.Reach (D : Steps P) : P → P → Prop where
  | refl (p : P) : D.Reach p p
  | head {p q r : P} : D.step p = some q → D.Reach q r → D.Reach p r

/-- The steps end, at one fixed point.  The field `less` is condition (b) of
the paper's conditions on a list of readings (`app:readings`), under which
Definition (desugar) (`def:desugar`) reads a program. -/
theorem Steps.fixed_point (D : Steps P) (p : P) :
    ∃ q, D.Reach p q ∧ D.step q = none ∧ ∀ r, D.Reach p r → D.step r = none → r = q := by
  have acc : Acc (fun a b => Less D.n (D.count a) (D.count b)) p := InvImage.accessible _ (less_wf _ _)
  induction acc with
  | intro p _ ih =>
    cases h : D.step p with
    | none =>
      refine ⟨p, .refl p, h, fun r hr _ => ?_⟩
      cases hr with
      | refl => rfl
      | head h' _ => rw [h] at h'; cases h'
    | some p' =>
      obtain ⟨q, hq, hn, hu⟩ := ih p' (D.less p p' h)
      refine ⟨q, .head h hq, hn, fun r hr hrn => ?_⟩
      cases hr with
      | refl => rw [h] at hrn; cases hrn
      | head h' hr' => rw [h] at h'; cases h'; exact hu r hr' hrn

noncomputable def Steps.fix (D : Steps P) (p : P) : P := Classical.choose (D.fixed_point p)

theorem Steps.fix_spec (D : Steps P) (p : P) : D.Reach p (D.fix p) ∧ D.step (D.fix p) = none :=
  ⟨(Classical.choose_spec (D.fixed_point p)).1, (Classical.choose_spec (D.fixed_point p)).2.1⟩

/-- A program to which no reading applies is its own fixed point (condition
(a) of `app:readings`). -/
theorem Steps.fix_kernel (D : Steps P) (p : P) (h : D.step p = none) : D.fix p = p :=
  ((Classical.choose_spec (D.fixed_point p)).2.2 p (.refl p) h).symm

theorem Steps.fix_idem (D : Steps P) (p : P) : D.fix (D.fix p) = D.fix p :=
  D.fix_kernel _ (D.fix_spec p).2

/-- What no step changes, the fixed point keeps. -/
theorem Steps.fix_keeps (D : Steps P) {A : Type} (std : P → A)
    (h : ∀ p q, D.step p = some q → std p = std q) (p : P) : std p = std (D.fix p) := by
  have : ∀ p q, D.Reach p q → std p = std q := by
    intro p q r
    induction r with
    | refl => rfl
    | head e _ ih => exact (h _ _ e).trans ih
  exact this _ _ (D.fix_spec p).1

end Generic

/-! ## The reading of a branching body -/

variable {S : Atoms}

/-- `if (c) return a; else return b;` read as `return c ? a : b;`. -/
def Body.unbranch : Body S → Body S
  | .decl τ x e B => .decl τ x e B.unbranch
  | .ite c a b => .ret (.cond c a b)
  | B => B

def CallOp.unbranch (c : CallOp S) : CallOp S := ⟨c.ret, c.params, c.body.unbranch⟩

def Decl.unbranch : Decl S → Decl S
  | .func h τ f ps B => .func h τ f ps B.unbranch
  | .struct h O fs c => .struct h O fs (c.map CallOp.unbranch)
  | d => d

def Item.unbranch : Item S → Item S
  | .decl d => .decl d.unbranch
  | .test t => .test t

def Program.unbranch (p : Program S) : Program S := ⟨p.items.map Item.unbranch⟩

def Body.Branches : Body S → Prop
  | .decl _ _ _ B => B.Branches
  | .ite _ _ _ => True
  | _ => False

def Decl.Branches : Decl S → Prop
  | .func _ _ _ _ B => B.Branches
  | .struct _ _ _ (some c) => c.body.Branches
  | _ => False

theorem Body.unbranch_clean : ∀ B : Body S, ¬ B.unbranch.Branches
  | .decl _ _ _ B => Body.unbranch_clean B
  | .ite _ _ _ => id
  | .ret _ => id
  | .loop _ _ _ _ => id

/-- Condition (b) of `app:readings`, for this reading: no branching body is
left. -/
theorem unbranch_clean (d : Decl S) : ¬ d.unbranch.Branches := by
  cases d with
  | concept => exact id
  | func h τ f ps B => exact Body.unbranch_clean B
  | struct h O fs c => cases c with
    | none => exact id
    | some c => exact Body.unbranch_clean c.body

theorem decls_unbranch : ∀ is : List (Item S), Item.decls (is.map Item.unbranch) = (Item.decls is).map Decl.unbranch
  | [] => rfl
  | .decl d :: is => by simp [Item.unbranch, Item.decls, decls_unbranch is]
  | .test t :: is => by simp [Item.unbranch, Item.decls, decls_unbranch is]

/-- The program is read declaration by declaration. -/
theorem unbranch_local (p : Program S) : p.unbranch.decls = p.decls.map Decl.unbranch :=
  decls_unbranch p.items

theorem tests_unbranch : ∀ is : List (Item S), Item.tests (is.map Item.unbranch) = Item.tests is
  | [] => rfl
  | .decl d :: is => by simp [Item.unbranch, Item.tests, tests_unbranch is]
  | .test t :: is => by simp [Item.unbranch, Item.tests, tests_unbranch is]

theorem Body.unbranch_subst (θ : TSubst S) : ∀ B : Body S, (B.subst θ).unbranch = B.unbranch.subst θ
  | .decl τ x e B => by simp only [Body.subst, Body.unbranch]; rw [Body.unbranch_subst θ B]
  | .ite c a b => rfl
  | .ret e => rfl
  | .loop i n s x => rfl

theorem inst_unbranch (σs : List (Ty S)) (d : Decl S) : d.unbranch.inst σs = (d.inst σs).map Decl.unbranch := by
  cases d with
  | concept => rfl
  | func h τ f ps B =>
    cases h with
    | none => rfl
    | some h =>
      simp only [Decl.unbranch, Decl.inst]
      split
      · simp [Decl.subst, Decl.unbranch, Body.unbranch_subst]
      · rfl
  | struct h O fs c =>
    cases h with
    | none => rfl
    | some h =>
      simp only [Decl.unbranch, Decl.inst]
      split
      · cases c with
        | none => simp [Decl.subst, Decl.unbranch]
        | some c => simp [Decl.subst, Decl.unbranch, CallOp.subst, CallOp.unbranch, Body.unbranch_subst]
      · rfl

/-! ### A body and its reading have the same values -/

theorem body_unbranch (Q : List (Decl S)) :
    ∀ (B : Body S) {η : Env S} {v : Value S}, EBody Q η B v ↔ EBody Q η B.unbranch v
  | .decl τ x e B, η, v => by
    constructor
    · intro h; cases h with
      | E_Decl he hb => exact .E_Decl he ((body_unbranch Q B).1 hb)
    · intro h; cases h with
      | E_Decl he hb => exact .E_Decl he ((body_unbranch Q B).2 hb)
  | .ite c a b, η, v => by
    constructor
    · intro h; cases h with
      | E_BranchTrue h₀ h₁ => exact .E_Return (.E_True h₀ h₁)
      | E_BranchFalse h₀ h₂ => exact .E_Return (.E_False h₀ h₂)
    · intro h
      cases h with
      | E_Return h =>
        cases h with
        | E_True h₀ h₁ => exact .E_BranchTrue h₀ h₁
        | E_False h₀ h₂ => exact .E_BranchFalse h₀ h₂
  | .ret _, _, _ => Iff.rfl
  | .loop _ _ _ _, _, _ => Iff.rfl

/-! ### Every expression has the same values among the read declarations -/

section Eval
variable {P : List (Decl S)}

theorem mem_unbranch {d : Decl S} (h : d ∈ P) : d.unbranch ∈ P.map Decl.unbranch := List.mem_map_of_mem h

theorem unbranch_func {d : Decl S} {h : Option (Header S)} {τ : Ty S} {f : Name} {ps : List (Param S)}
    {B : Body S} (e : d.unbranch = .func h τ f ps B) : ∃ B₀, d = .func h τ f ps B₀ ∧ B = B₀.unbranch := by
  cases d with
  | func => simp [Decl.unbranch] at e; obtain ⟨rfl, rfl, rfl, rfl, rfl⟩ := e; exact ⟨_, rfl, rfl⟩
  | concept => simp [Decl.unbranch] at e
  | struct => simp [Decl.unbranch] at e

theorem unbranch_struct {d : Decl S} {h : Option (Header S)} {O : Name} {fs : List (Ty S × Name)}
    {c : Option (CallOp S)} (e : d.unbranch = .struct h O fs c) :
    ∃ c₀, d = .struct h O fs c₀ ∧ c = c₀.map CallOp.unbranch := by
  cases d with
  | struct => simp [Decl.unbranch] at e; obtain ⟨rfl, rfl, rfl, rfl⟩ := e; exact ⟨_, rfl, rfl⟩
  | concept => simp [Decl.unbranch] at e
  | func => simp [Decl.unbranch] at e

theorem mem_unbranch_inv {d' : Decl S} (h : d' ∈ P.map Decl.unbranch) : ∃ d ∈ P, d.unbranch = d' := by
  obtain ⟨d, hd, e⟩ := List.mem_map.1 h; exact ⟨d, hd, e⟩

mutual
theorem eval_fwd {η : Env S} {e : Expr S} {v : Value S} (h : Eval P η e v) :
    Eval (P.map Decl.unbranch) η e v :=
  match h with
  | .E_Var h => .E_Var h
  | .E_Const => .E_Const
  | .E_Un h e => .E_Un (eval_fwd h) e
  | .E_Op h₁ h₂ e => .E_Op (eval_fwd h₁) (eval_fwd h₂) e
  | .E_POp h₁ h₂ e => .E_POp (eval_fwd h₁) (eval_fwd h₂) e
  | .E_True h₀ h₁ => .E_True (eval_fwd h₀) (eval_fwd h₁)
  | .E_False h₀ h₂ => .E_False (eval_fwd h₀) (eval_fwd h₂)
  | .E_Call hm hts ha hb =>
    .E_Call (mem_unbranch hm) hts (eargs_fwd ha) ((body_unbranch _ _).1 (ebody_fwd hb))
  | .E_Use hm hi hts ha hb => by
    have hi' := inst_unbranch _ _ ▸ congrArg (Option.map Decl.unbranch) hi
    simp only [Option.map_some] at hi'
    exact .E_Use (mem_unbranch hm) hi' hts (eargs_fwd ha) ((body_unbranch _ _).1 (ebody_fwd hb))
  | .E_ObjCall he hm ha hb =>
    .E_ObjCall (eval_fwd he) (mem_unbranch hm) (eargs_fwd ha) ((body_unbranch _ _).1 (ebody_fwd hb))
  | .E_ObjUse he hm hi ha hb => by
    have hi' := inst_unbranch _ _ ▸ congrArg (Option.map Decl.unbranch) hi
    simp only [Option.map_some] at hi'
    exact .E_ObjUse (eval_fwd he) (mem_unbranch hm) hi' (eargs_fwd ha)
      ((body_unbranch _ _).1 (ebody_fwd hb))
  | .E_Agg ha => .E_Agg (eargs_fwd ha)
  | .E_Mem he hh hm hk hv => .E_Mem (eval_fwd he) hh (mem_unbranch hm) hk hv
  | .E_Cast he e => .E_Cast (eval_fwd he) e
  | .E_Cid => .E_Cid
theorem eargs_fwd {η : Env S} {es : List (Expr S)} {vs : List (Value S)} (h : EArgs P η es vs) :
    EArgs (P.map Decl.unbranch) η es vs :=
  match h with
  | .nil => .nil
  | .cons he hs => .cons (eval_fwd he) (eargs_fwd hs)
theorem estep_fwd {η : Env S} {s : Step S} {v : Value S} (h : EStep P η s v) :
    EStep (P.map Decl.unbranch) η s v :=
  match h with
  | .E_Assign he => .E_Assign (eval_fwd he)
  | .E_StepTrue h₀ h₁ => .E_StepTrue (eval_fwd h₀) (eval_fwd h₁)
  | .E_StepFalse h₀ h₂ => .E_StepFalse (eval_fwd h₀) (eval_fwd h₂)
theorem ebody_fwd {η : Env S} {B : Body S} {v : Value S} (h : EBody P η B v) :
    EBody (P.map Decl.unbranch) η B v :=
  match h with
  | .E_Decl he hb => .E_Decl (eval_fwd he) (ebody_fwd hb)
  | .E_Return he => .E_Return (eval_fwd he)
  | .E_BranchTrue h₀ h₁ => .E_BranchTrue (eval_fwd h₀) (eval_fwd h₁)
  | .E_BranchFalse h₀ h₂ => .E_BranchFalse (eval_fwd h₀) (eval_fwd h₂)
  | .E_Loop hn hx hs hv => .E_Loop hn hx (fun k hk => estep_fwd (hs k hk)) hv
end

mutual
theorem eval_bwd {η : Env S} {e : Expr S} {v : Value S} (h : Eval (P.map Decl.unbranch) η e v) :
    Eval P η e v :=
  match h with
  | .E_Var h => .E_Var h
  | .E_Const => .E_Const
  | .E_Un h e => .E_Un (eval_bwd h) e
  | .E_Op h₁ h₂ e => .E_Op (eval_bwd h₁) (eval_bwd h₂) e
  | .E_POp h₁ h₂ e => .E_POp (eval_bwd h₁) (eval_bwd h₂) e
  | .E_True h₀ h₁ => .E_True (eval_bwd h₀) (eval_bwd h₁)
  | .E_False h₀ h₂ => .E_False (eval_bwd h₀) (eval_bwd h₂)
  | .E_Call hm hts ha hb => by
    have ha' := eargs_bwd ha; have hb' := ebody_bwd hb
    obtain ⟨d, hd, e⟩ := mem_unbranch_inv hm
    obtain ⟨B₀, rfl, rfl⟩ := unbranch_func e
    exact .E_Call hd hts ha' ((body_unbranch _ _).2 hb')
  | .E_Use hm hi hts ha hb => by
    have ha' := eargs_bwd ha; have hb' := ebody_bwd hb
    obtain ⟨d, hd, e⟩ := mem_unbranch_inv hm
    obtain ⟨B₀, rfl, rfl⟩ := unbranch_func e
    rw [← e, inst_unbranch] at hi
    obtain ⟨d', hd', e'⟩ := Option.map_eq_some_iff.1 hi
    obtain ⟨B₁, rfl, rfl⟩ := unbranch_func e'
    exact .E_Use hd hd' hts ha' ((body_unbranch _ _).2 hb')
  | .E_ObjCall he hm ha hb => by
    have he' := eval_bwd he; have ha' := eargs_bwd ha; have hb' := ebody_bwd hb
    obtain ⟨d, hd, e⟩ := mem_unbranch_inv hm
    obtain ⟨c₀, rfl, hc⟩ := unbranch_struct e
    cases c₀ with
    | none => cases hc
    | some c₀ =>
      simp only [Option.map_some, CallOp.unbranch, Option.some.injEq, CallOp.mk.injEq] at hc
      obtain ⟨rfl, rfl, rfl⟩ := hc
      exact .E_ObjCall he' hd ha' ((body_unbranch _ _).2 hb')
  | .E_ObjUse he hm hi ha hb => by
    have he' := eval_bwd he; have ha' := eargs_bwd ha; have hb' := ebody_bwd hb
    obtain ⟨d, hd, e⟩ := mem_unbranch_inv hm
    obtain ⟨c₀, rfl, rfl⟩ := unbranch_struct e
    rw [← e, inst_unbranch] at hi
    obtain ⟨d', hd', e'⟩ := Option.map_eq_some_iff.1 hi
    obtain ⟨c₁, rfl, hc⟩ := unbranch_struct e'
    cases c₁ with
    | none => cases hc
    | some c₁ =>
      simp only [Option.map_some, CallOp.unbranch, Option.some.injEq, CallOp.mk.injEq] at hc
      obtain ⟨rfl, rfl, rfl⟩ := hc
      exact .E_ObjUse he' hd hd' ha' ((body_unbranch _ _).2 hb')
  | .E_Agg ha => .E_Agg (eargs_bwd ha)
  | .E_Mem he hh hm hk hv => by
    have he' := eval_bwd he
    obtain ⟨d, hd, e⟩ := mem_unbranch_inv hm
    obtain ⟨c₀, rfl, rfl⟩ := unbranch_struct e
    exact .E_Mem (eval_bwd he) hh hd hk hv
  | .E_Cast he e => .E_Cast (eval_bwd he) e
  | .E_Cid => .E_Cid
theorem eargs_bwd {η : Env S} {es : List (Expr S)} {vs : List (Value S)}
    (h : EArgs (P.map Decl.unbranch) η es vs) : EArgs P η es vs :=
  match h with
  | .nil => .nil
  | .cons he hs => .cons (eval_bwd he) (eargs_bwd hs)
theorem estep_bwd {η : Env S} {s : Step S} {v : Value S} (h : EStep (P.map Decl.unbranch) η s v) :
    EStep P η s v :=
  match h with
  | .E_Assign he => .E_Assign (eval_bwd he)
  | .E_StepTrue h₀ h₁ => .E_StepTrue (eval_bwd h₀) (eval_bwd h₁)
  | .E_StepFalse h₀ h₂ => .E_StepFalse (eval_bwd h₀) (eval_bwd h₂)
theorem ebody_bwd {η : Env S} {B : Body S} {v : Value S} (h : EBody (P.map Decl.unbranch) η B v) :
    EBody P η B v :=
  match h with
  | .E_Decl he hb => .E_Decl (eval_bwd he) (ebody_bwd hb)
  | .E_Return he => .E_Return (eval_bwd he)
  | .E_BranchTrue h₀ h₁ => .E_BranchTrue (eval_bwd h₀) (eval_bwd h₁)
  | .E_BranchFalse h₀ h₂ => .E_BranchFalse (eval_bwd h₀) (eval_bwd h₂)
  | .E_Loop hn hx hs hv => .E_Loop hn hx (fun k hk => estep_bwd (hs k hk)) hv
termination_by structural h
end

/-- **Every expression has the same values among the read declarations.** -/
theorem eval_unbranch {η : Env S} {e : Expr S} {v : Value S} :
    Eval P η e v ↔ Eval (P.map Decl.unbranch) η e v := ⟨eval_fwd, eval_bwd⟩

end Eval

/-! ## The reading as rewriting steps, and its fixed point -/

/-- The program branches somewhere. -/
def Program.Branches (p : Program S) : Prop := ∃ d ∈ p.decls, d.Branches

theorem unbranch_prog_clean (p : Program S) : ¬ p.unbranch.Branches := by
  rintro ⟨d', hd', hb⟩
  rw [unbranch_local] at hd'
  obtain ⟨d, _, rfl⟩ := List.mem_map.1 hd'
  exact unbranch_clean d hb

open Classical in
/-- The reading as steps on programs: one step reads the whole program, if
it branches anywhere; the count is the number of programs that branch, at
one place. -/
noncomputable def unbranchSteps : Steps (Program S) where
  step p := if p.Branches then some p.unbranch else none
  n := 1
  count p k := if k = 0 ∧ p.Branches then 1 else 0
  less p q h := by
    by_cases hb : p.Branches
    · simp only [hb, ↓reduceIte, Option.some.injEq] at h
      subst h
      refine ⟨0, by omega, ?_, fun j hj => ?_⟩
      · simp [hb, unbranch_prog_clean p]
      · have : j ≠ 0 := by omega
        simp [this]
    · simp [hb] at h

/-- The fixed point of the steps of this reading has no branching body left. -/
theorem unbranch_fix_clean (p : Program S) : ¬ (unbranchSteps.fix p).Branches := by
  intro hb
  have h := (unbranchSteps.fix_spec p).2
  simp [unbranchSteps] at h
  exact h hb

/-! ## The tests: held, and their images in the read program -/

section Tests
variable (T : Target S)

theorem items_hold_unbranch : ∀ (is : List (Item S)) (pre : List (Decl S)),
    ItemsHold pre is → ItemsHold (pre.map Decl.unbranch) (is.map Item.unbranch)
  | [], _, _ => trivial
  | .decl d :: is, pre, h => by
    show ItemsHold (pre.map Decl.unbranch ++ [d.unbranch]) _
    have := items_hold_unbranch is (pre ++ [d]) h
    simpa using this
  | .test t :: is, pre, h => ⟨eval_unbranch.1 h.1, items_hold_unbranch is pre h.2⟩

/-- The tests of the read program hold where those of the program hold. -/
theorem holds_unbranch (p : Program S) (hh : p.holds) : p.unbranch.holds :=
  items_hold_unbranch p.items [] hh

/-- A test of the program, at each value it has among the declarations
before it, has images in the read declarations before it that evaluate to
that value and nothing else, as an open term and as the closed let chain. -/
def SugarAgrees (pre : List (Decl S)) (tds : List (Tm S)) (t : Test S) : Prop :=
  ∀ c, Eval pre [] t (.atom c) → ∀ tt, Tr (pre.map Decl.unbranch) [] [] t (.atom S.bool) tt →
    (∀ w, T.ev (genv tds) tt w ↔ w = .const c) ∧ T.ev [] (letChain 0 tds tt) (.const c)

/-- Over the items: by the program prefix `pre`, an agreement in the read
prefix gives `SugarAgrees` in the program prefix. -/
def ItemsWithU (pre : List (Decl S)) (tds : List (Tm S)) : List (Item S) → Prop
  | [] => True
  | .decl d :: is => ∀ td, DTr (pre.map Decl.unbranch) d.unbranch td →
      ItemsWithU (pre ++ [d]) (tds ++ [td]) is
  | .test t :: is => SugarAgrees T pre tds t ∧ ItemsWithU pre tds is

theorem items_sugar : ∀ (is : List (Item S)) (pre : List (Decl S)) (tds : List (Tm S)),
    ItemsWith (TestAgrees T) (pre.map Decl.unbranch) tds (is.map Item.unbranch) →
    ItemsWithU T pre tds is
  | [], _, _, _ => trivial
  | .decl d :: is, pre, tds, h => fun td htd => by
    have := h.2 td htd
    exact items_sugar is (pre ++ [d]) (tds ++ [td]) (by simpa using this)
  | .test t :: is, pre, tds, h =>
    ⟨fun c hv tt htr => h.1.2 c (eval_unbranch.1 hv) tt htr, items_sugar is pre tds h.2⟩

/-- **The reading keeps every value** (Definition (Adequate list),
`def:adequatereading`, for this reading).  If the read program is
admitted, then every test of the program, at each value
it has, has images in the read program that evaluate to that value and
nothing else (`SugarAgrees`), each in the declarations before it. -/
theorem sugar_agreement (p : Program S) {R : Ranking p.unbranch.decls} (had : p.unbranch.admitted R)
     :
    ItemsWithU T [] [] p.items :=
  items_sugar T p.items [] [] (tests_agreement T p.unbranch had)

end Tests

end Jlt.Featherweight
