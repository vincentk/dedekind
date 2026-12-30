import Jlt.Featherweight

/-!
# Values at a type, and what the proofs of totality share

The notions on which `Jlt.Instances` proves theorems `thm:fjlt:functions` and
`thm:fjlt:templates` of the paper (`sections/2-fjlt.tex`):

* `VTy P v τ`: the value `v` has the type `τ`, relative to the declarations
  `P`; `Agree P η Γ`: every variable of `Γ` has a value of its type in `η`.
* `guards_then`, `guards_else`: what a test of a divisor against zero says.
* `DeclsOK`: each declaration ok in those before it.
* `ItemsBool`: each test has exactly one value, `true` or `false`.
-/

set_option autoImplicit false

namespace Jlt.Featherweight

variable {S : Atoms}

/-- Under no constraint nothing is named. -/
theorem names_nil' {P : List (Decl S)} {Q : Constr S} (h : Names P [] Q) : False := by
  induction h with
  | here h => exact nomatch h
  | unfold _ _ _ _ ih => exact ih

/-! ## Values at a type -/

mutual
/-- `v : τ`: an atom's value at its atom, a tuple at a struct whose fields it
fills. -/
inductive VTy (P : List (Decl S)) : Value S → Ty S → Prop
  | atom {c : S.V} {b : S.A} : S.atomOf c = b → VTy P (.atom c) (.atom b)
  | tuple {vs : List (Value S)} {O : Name} {fs : List (Ty S × Name)} {c : Option (CallOp S)} :
      Decl.struct none O fs c ∈ P → VTys P vs (fs.map Prod.fst) → VTy P (.tuple vs) (.str O)
  /-- A tuple at a struct template applied, whose fields it fills at the
  arguments (added in stage 3). -/
  | tupleApp {vs : List (Value S)} {O : Name} {h : Header S} {fs : List (Ty S × Name)}
      {c : Option (CallOp S)} {σs : List (Ty S)} :
      Decl.struct (some h) O fs c ∈ P → σs.length = h.params.length →
      VTys P vs ((fs.map fun f => (f.1.subst (TSubst.mk h.params σs), f.2)).map Prod.fst) →
      VTy P (.tuple vs) (.app O σs)
/-- `vᵢ : τᵢ` for each `i`. -/
inductive VTys (P : List (Decl S)) : List (Value S) → List (Ty S) → Prop
  | nil : VTys P [] []
  | cons {v : Value S} {vs : List (Value S)} {τ : Ty S} {τs : List (Ty S)} :
      VTy P v τ → VTys P vs τs → VTys P (v :: vs) (τ :: τs)
end

/-- The environment `η` agrees with the context `Γ`. -/
def Agree (P : List (Decl S)) (η : Env S) (Γ : Ctx S) : Prop :=
  ∀ x τ, Γ.lookup x = some τ → ∃ v, η.lookup x = some v ∧ VTy P v τ

theorem vty_atom {P : List (Decl S)} {v : Value S} {b : S.A} (h : VTy P v (.atom b)) :
    ∃ c, v = .atom c ∧ S.atomOf c = b := by
  cases h with
  | atom hc => exact ⟨_, rfl, hc⟩

/-- At a type that is no atom, the conversion is the value itself. -/
theorem Value.conv_not_atom {τ : Ty S} (hτ : ∀ b, τ ≠ .atom b) (v : Value S) : v.conv τ = v := by
  cases v <;> cases τ <;> first | rfl | exact absurd rfl (hτ _)

/-- A value of a type that casts to `τ`, converted to `τ`, is of type `τ`. -/
theorem vty_conv {P : List (Decl S)} {v : Value S} {τ' τ : Ty S} (hv : VTy P v τ')
    (h : Casts τ' τ) : VTy P (v.conv τ) τ := by
  cases h with
  | atom hc =>
    obtain ⟨c, rfl, rfl⟩ := vty_atom hv
    exact .atom (S.cast_ok _ _ hc)
  | var α => cases hv
  | str O => rwa [Value.conv_not_atom (τ := .str O) (fun _ h => nomatch h)]
  | app O σs => rwa [Value.conv_not_atom (τ := .app O σs) (fun _ h => nomatch h)]

theorem vty_str {P : List (Decl S)} {v : Value S} {O : Name} (h : VTy P v (.str O)) :
    ∃ vs fs c, v = .tuple vs ∧ Decl.struct none O fs c ∈ P ∧ VTys P vs (fs.map Prod.fst) := by
  cases h with
  | tuple hm hvs => exact ⟨_, _, _, rfl, hm, hvs⟩

theorem lookup_cons {β : Type} (x k : Name) (b : β) (l : List (Name × β)) :
    ((k, b) :: l).lookup x = if x = k then some b else l.lookup x := by
  simp only [List.lookup]
  cases h : (x == k) <;> simp_all

theorem agree_nil (P : List (Decl S)) (η : Env S) : Agree P η [] := fun _ _ h => nomatch h

theorem agree_cons {P : List (Decl S)} {η : Env S} {Γ : Ctx S} {x : Name} {v : Value S} {τ : Ty S}
    (hA : Agree P η Γ) (hv : VTy P v τ) : Agree P ((x, v) :: η) ((x, τ) :: Γ) := by
  intro y σ hy
  rw [lookup_cons] at hy ⊢
  by_cases e : y = x
  · simp only [e, ite_true, Option.some.injEq] at hy ⊢
    exact ⟨v, rfl, hy ▸ hv⟩
  · simp only [e, ite_false] at hy ⊢
    exact hA y σ hy

theorem agree_set {P : List (Decl S)} {η : Env S} {Γ : Ctx S} {x : Name} {v : Value S} {τ : Ty S}
    (hA : Agree P η Γ) (hx : Γ.lookup x = some τ) (hv : VTy P v τ) : Agree P ((x, v) :: η) Γ := by
  intro y σ hy
  rw [lookup_cons]
  by_cases e : y = x
  · subst e
    rw [hx] at hy
    simp only [ite_true]
    exact ⟨v, rfl, Option.some.inj hy ▸ hv⟩
  · simp only [e, ite_false]
    exact hA y σ hy

theorem agree_zip {P : List (Decl S)} {η : Env S} {Γ : Ctx S} (xs : List Name) :
    ∀ {vs : List (Value S)} {ts : List (Ty S)}, VTys P vs ts → Agree P η Γ →
      Agree P (xs.zip vs ++ η) (xs.zip ts ++ Γ) := by
  induction xs with
  | nil => intro vs ts _ hA; simpa using hA
  | cons x xs ih =>
    intro vs ts hv hA
    cases hv with
    | nil => simpa using hA
    | cons hv hvs => exact agree_cons (ih hvs hA) hv

theorem ctx_eq (ps : List (Param S)) : ctx ps = (ps.map Param.name).zip (ps.map Param.ty) := by
  induction ps with
  | nil => rfl
  | cons p ps ih => simp [ctx] at ih ⊢; exact ih

theorem fieldCtx_eq (fs : List (Ty S × Name)) :
    fieldCtx fs = (fs.map Prod.snd).zip (fs.map Prod.fst) := by
  induction fs with
  | nil => rfl
  | cons f fs ih => simp [fieldCtx] at ih ⊢; exact ih

theorem agree_params {P : List (Decl S)} {ps : List (Param S)} {vs : List (Value S)}
    (hv : VTys P vs (ps.map Param.ty)) : Agree P (bindParams ps vs) (ctx ps) := by
  have h := agree_zip (ps.map Param.name) hv (agree_nil P [])
  rw [ctx_eq]
  simpa [bindParams] using h

theorem agree_call {P : List (Decl S)} {ps : List (Param S)} {vs : List (Value S)}
    {fs : List (Ty S × Name)} {ws : List (Value S)}
    (hv : VTys P vs (ps.map Param.ty)) (hw : VTys P ws (fs.map Prod.fst)) :
    Agree P (bindParams ps vs ++ bindFields fs ws) (ctx ps ++ fieldCtx fs) := by
  have hf := agree_zip (fs.map Prod.snd) hw (agree_nil P [])
  simp only [List.append_nil] at hf
  rw [ctx_eq, fieldCtx_eq]
  exact agree_zip (ps.map Param.name) hv hf

/-- The field `y` of a tuple of the struct's field types. -/
theorem field_val {P : List (Decl S)} {y : Name} {τ : Ty S} :
    ∀ {fs : List (Ty S × Name)} {vs : List (Value S)}, fieldTy fs y = some τ →
      VTys P vs (fs.map Prod.fst) → ∃ k v, fieldIdx fs y = some k ∧ vs[k]? = some v ∧ VTy P v τ
  | [], _, hf, _ => nomatch hf
  | f :: fs, _, hf, hv => by
    cases hv with
    | cons hv0 hvs =>
      by_cases e : f.2 = y
      · simp only [fieldTy, e, ite_true, Option.some.injEq] at hf
        subst hf
        exact ⟨0, _, by simp [fieldIdx, e], rfl, hv0⟩
      · simp only [fieldTy, e, ite_false] at hf
        obtain ⟨k, v, hk, hvk, hvt⟩ := field_val hf hvs
        exact ⟨k + 1, v, by simp [fieldIdx, e, hk], by simpa using hvk, hvt⟩

/-- The counter is a `size_t`. -/
theorem index_size (k : Nat) : S.atomOf (S.index k) = S.size := by
  induction k with
  | zero => exact S.zero_size
  | succ k ih => exact S.inc_size _ ih

/-- A sequence built one step at a time: the values of a loop. -/
theorem seq_exists {α : Type} {Q : α → Prop} {R : Nat → α → α → Prop} (a : α) (ha : Q a)
    (h : ∀ k x, Q x → ∃ y, R k x y ∧ Q y) :
    ∃ w : Nat → α, w 0 = a ∧ ∀ k, Q (w k) ∧ R k (w k) (w (k + 1)) := by
  let f : Nat → {x // Q x} := fun n =>
    Nat.rec ⟨a, ha⟩ (fun k x => ⟨Classical.choose (h k x.1 x.2), (Classical.choose_spec (h k x.1 x.2)).2⟩) n
  refine ⟨fun n => (f n).1, rfl, fun k => ⟨(f k).2, ?_⟩⟩
  exact (Classical.choose_spec (h k (f k).1 (f k).2)).1

/-! ## Guards -/

theorem guards_then {c d : Expr S} (h : d ∈ (guards c).1) :
    ∃ o z, c = .bin o d (.const z) ∧ S.zeroTest o z = some false := by
  unfold guards at h
  split at h
  · rename_i o d' z
    split at h
    · simp at h
    · rename_i hz; simp at h; subst h; exact ⟨o, z, rfl, hz⟩
    · simp at h
  · simp at h

theorem guards_else {c d : Expr S} (h : d ∈ (guards c).2) :
    ∃ o z, c = .bin o d (.const z) ∧ S.zeroTest o z = some true := by
  unfold guards at h
  split at h
  · rename_i o d' z
    split at h
    · rename_i hz; simp at h; subst h; exact ⟨o, z, rfl, hz⟩
    · simp at h
    · simp at h
  · simp at h

/-! ## Declarations and tests -/

/-- Each declaration ok in those before it. -/
def DeclsOK : List (Decl S) → List (Decl S) → Prop
  | _, [] => True
  | pre, d :: ds => DeclOK pre d ∧ DeclsOK (pre ++ [d]) ds

theorem items_decls : ∀ (is : List (Item S)) (pre : List (Decl S)), ItemsOK pre is →
    DeclsOK pre (Item.decls is)
  | [], _, _ => trivial
  | .decl _ :: is, _, h => ⟨h.1, items_decls is _ h.2⟩
  | .test _ :: is, pre, h => items_decls is pre h.2

/-- Each test has a value `true` or `false`, among the declarations before it,
and no other. -/
def ItemsBool : List (Decl S) → List (Item S) → Prop
  | _, [] => True
  | pre, .decl d :: is => ItemsBool (pre ++ [d]) is
  | pre, .test t :: is =>
    (∃ c, Eval pre [] t (.atom c) ∧ (c = S.tt ∨ c = S.ff) ∧
      ∀ v, Eval pre [] t v → v = .atom c) ∧ ItemsBool pre is

/-! ## Listing 1 -/

namespace Listings

theorem listing1_admitted : listing1.admitted := by
  have hD : ∀ d ∈ listing1.decls, d.Deducible := by
    simp [Program.decls, Item.decls, Decl.Deducible, litD, flipD]
  have hR : ItemsReq [] listing1.items := by
    simp [ItemsReq, Decl.reqCalls, Decl.fname, litD, flipD]
  refine ⟨listing1_ok, ?_, ?_, ?_, ?_, hD, hR, noSelf_of_check rfl⟩
  · simp only [Program.decls, Item.decls]
    refine fa_cons ?_ (fa_cons ?_ fa_nil)
    · simp [Decl.Cond, Body.Cond, Expr.Guarded, litD]
    · simp [Decl.Cond, Body.Cond, Expr.Guarded, flipD]
  · simp only [Item.tests]
    refine fa_cons ?_ fa_nil
    simp [Expr.Guarded, Expr.GuardedL, flipTest]
  · simp only [Program.decls, Item.decls]
    refine fa_cons ?_ (fa_cons ?_ fa_nil)
    · simp [Decl.Fresh, Body.Fresh, litD]
    · simp [Decl.Fresh, Body.Fresh, flipD]
  · simp [ItemsSat, Decl.Sat, Body.Sat, Expr.Sat, Expr.SatL, litD, flipD, flipTest]

end Listings

end Jlt.Featherweight
