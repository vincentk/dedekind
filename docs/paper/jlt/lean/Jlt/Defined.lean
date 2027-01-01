import Jlt.Criteria

/-!
# Definedness at FJlt, form by form, on a typed refinement of `fsig`

The sorts of `fsig` carry no type, so definedness is not preserved form by
form there (`Jlt.Criteria.df_un_fails`).  Here each sort of `fsig` is
annotated by what the typing judgment of the source adds: at an expression,
the expression, its type and the divisors its guards make safe; at the
arguments, the expressions and their types; at a step and a body, the step
or body and its type.  Each form carries the side conditions of its typing
rule on the annotations of its parts (`Ok`): the signature `tsig` is the
refinement `Sig.refine` of `fsig`, whose terms are typing derivations, and
whose evaluation is that of the term of `fsig` they erase to (`eval_erase`).

The property preserved is `Defined` with a range that is the invariant of
the totality proof of `Jlt.Instances` (`prog3_e`): a value of the type,
which is the value of the rules of the annotated expression and its only one.
The value of the rules enters because two forms ask more of a part than that
it has a value: the divisor of `⊘` is non-zero by a guard, which speaks of
the value of the rules of the divisor written the same (`GOK3`); a required
expression, a body of a declaration, quantify over the values of the rules.
-/

set_option autoImplicit false

namespace Jlt.Defined

open Jlt.Featherweight Jlt.Closure Jlt.Criteria

variable {S : Atoms}

/-- The annotation of each sort of `fsig`. -/
def Ann : FSort S → Type
  | .expr .. => Expr S × Ty S × List (Expr S)
  | .args .. => List (Expr S) × List (Ty S) × List (Expr S)
  | .step .. => Name × Step S × Ty S
  | .body .. => Body S × Ty S
  | _ => Unit

/-- The side conditions of each form on the annotations: the typing rule of
the source that the form is the image of. -/
def Ok : {s : FSort S} → (φ : FForm s) → Ann s → ((j : Fin φ.arity) → Ann (φ.part j)) → Prop
  | .expr _ _ Γ, .var x _, a, _ => a.1 = .var x ∧ Γ.lookup x = some a.2.1
  | .expr _ _ _, .const c, a, _ =>
      (a.1 = .const c ∧ a.2.1 = .atom (S.atomOf c)) ∨
      (∃ C σs b, a.1 = .cid C σs b ∧ c = S.ofBool b ∧ a.2.1 = .atom S.bool)
  | .expr _ _ _, .un u, a, as =>
      a.1 = .un u (as ⟨0, lt0⟩).1 ∧ (as ⟨0, lt0⟩).2.2 = a.2.2 ∧
      ∃ b₁ b, S.unTy u b₁ = some b ∧ a.2.1 = .atom b ∧ (as ⟨0, lt0⟩).2.1 = .atom b₁
  | .expr _ _ _, .bin o, a, as =>
      a.1 = .bin o (as ⟨0, lt0⟩).1 (as ⟨1, lt1⟩).1 ∧
      (as ⟨0, lt0⟩).2.2 = a.2.2 ∧ (as ⟨1, lt1⟩).2.2 = a.2.2 ∧
      ∃ b₁ b₂ b, S.binTy o b₁ b₂ = some b ∧ a.2.1 = .atom b ∧
        (as ⟨0, lt0⟩).2.1 = .atom b₁ ∧ (as ⟨1, lt1⟩).2.1 = .atom b₂
  | .expr _ _ _, .div o, a, as =>
      a.1 = .pbin o (as ⟨0, lt0⟩).1 (as ⟨1, lt1⟩).1 ∧
      (as ⟨0, lt0⟩).2.2 = a.2.2 ∧ (as ⟨1, lt1⟩).2.2 = a.2.2 ∧ (as ⟨1, lt1⟩).1 ∈ a.2.2 ∧
      ∃ b₁ b₂ b, S.pbinTy o b₁ b₂ = some b ∧ a.2.1 = .atom b ∧
        (as ⟨0, lt0⟩).2.1 = .atom b₁ ∧ (as ⟨1, lt1⟩).2.1 = .atom b₂
  | .expr _ _ _, .cond, a, as =>
      a.1 = .cond (as ⟨0, lt0⟩).1 (as ⟨1, lt1⟩).1 (as ⟨2, lt2⟩).1 ∧
      (as ⟨0, lt0⟩).2.1 = .atom S.bool ∧ (as ⟨1, lt1⟩).2.1 = a.2.1 ∧ (as ⟨2, lt2⟩).2.1 = a.2.1 ∧
      (as ⟨0, lt0⟩).2.2 = a.2.2 ∧ (as ⟨1, lt1⟩).2.2 = (guards (as ⟨0, lt0⟩).1).1 ++ a.2.2 ∧
      (as ⟨2, lt2⟩).2.2 = (guards (as ⟨0, lt0⟩).1).2 ++ a.2.2
  | .expr _ _ _, .cast τ' τ _, a, as =>
      a.1 = .cast τ (as ⟨0, lt0⟩).1 ∧ a.2.1 = τ ∧ (as ⟨0, lt0⟩).2.1 = τ' ∧
      (as ⟨0, lt0⟩).2.2 = a.2.2
  | .expr _ _ _, .call f ps _ τ _ _, a, as =>
      a.1 = .call f (ps.map Param.ty) (as ⟨0, lt0⟩).1 ∧ a.2.1 = τ ∧
      (as ⟨0, lt0⟩).2.1 = ps.map Param.ty ∧ (as ⟨0, lt0⟩).2.2 = a.2.2
  | .expr _ _ _, .use αs _ ps _ τ f σs _ _ _, a, as =>
      a.1 = .call f (ps.map fun p => p.ty.subst (TSubst.mk αs σs)) (as ⟨1, lt1⟩).1 ∧
      a.2.1 = τ.subst (TSubst.mk αs σs) ∧
      (as ⟨1, lt1⟩).2.1 = ps.map (fun p => p.ty.subst (TSubst.mk αs σs)) ∧
      (as ⟨1, lt1⟩).2.2 = a.2.2
  | .expr _ _ _, .req ps _ r τ _ _ _ _, a, as =>
      a.1 = r.substVars ((ps.map Param.name).zip (as ⟨0, lt0⟩).1) ∧ a.2.1 = τ ∧
      (as ⟨0, lt0⟩).2.1 = ps.map Param.ty ∧ (as ⟨0, lt0⟩).2.2 = a.2.2
  | .expr _ _ _, .conv ps _ r τ _ _ _ _, a, as =>
      a.1 = .cast τ (r.substVars ((ps.map Param.name).zip (as ⟨0, lt0⟩).1)) ∧ a.2.1 = τ ∧
      (as ⟨0, lt0⟩).2.1 = ps.map Param.ty ∧ (as ⟨0, lt0⟩).2.2 = a.2.2
  | .expr _ _ _, .obj O _ τ ps _ _ _, a, as =>
      a.1 = .ocall (.str O) (as ⟨0, lt0⟩).1 (as ⟨1, lt1⟩).1 ∧ a.2.1 = τ ∧
      (as ⟨0, lt0⟩).2.1 = .str O ∧ (as ⟨1, lt1⟩).2.1 = ps.map Param.ty ∧
      (as ⟨0, lt0⟩).2.2 = a.2.2 ∧ (as ⟨1, lt1⟩).2.2 = a.2.2
  | .expr _ _ _, .objUse O σs αs _ _ τ ps _ _ _ _, a, as =>
      a.1 = .ocall (.app O σs) (as ⟨0, lt0⟩).1 (as ⟨2, lt2⟩).1 ∧
      a.2.1 = τ.subst (TSubst.mk αs σs) ∧ (as ⟨0, lt0⟩).2.1 = .app O σs ∧
      (as ⟨2, lt2⟩).2.1 = ps.map (fun p => p.ty.subst (TSubst.mk αs σs)) ∧
      (as ⟨0, lt0⟩).2.2 = a.2.2 ∧ (as ⟨2, lt2⟩).2.2 = a.2.2
  | .expr P _ _, .agg, a, as =>
      (as ⟨0, lt0⟩).2.2 = a.2.2 ∧
      ((∃ O fs c, Decl.struct none O fs c ∈ P ∧ a.1 = .agg (.str O) (as ⟨0, lt0⟩).1 ∧
          a.2.1 = .str O ∧ (as ⟨0, lt0⟩).2.1 = fs.map Prod.fst) ∨
       (∃ O σs αs Qs fs c, Decl.struct (some ⟨αs, Qs⟩) O fs c ∈ P ∧ σs.length = αs.length ∧
          a.1 = .agg (.app O σs) (as ⟨0, lt0⟩).1 ∧ a.2.1 = .app O σs ∧
          (as ⟨0, lt0⟩).2.1 = fs.map (fun f => f.1.subst (TSubst.mk αs σs))))
  | .expr _ _ _, .mem O _ _ y τ _ _ _ _, a, as =>
      a.1 = .mem (.str O) (as ⟨0, lt0⟩).1 y ∧ a.2.1 = τ ∧ (as ⟨0, lt0⟩).2.1 = .str O ∧
      (as ⟨0, lt0⟩).2.2 = a.2.2
  | .expr _ _ _, .memUse O σs h _ _ y τ _ _ _ _ _, a, as =>
      a.1 = .mem (.app O σs) (as ⟨0, lt0⟩).1 y ∧ a.2.1 = τ.subst (TSubst.mk h.params σs) ∧
      (as ⟨0, lt0⟩).2.1 = .app O σs ∧ (as ⟨0, lt0⟩).2.2 = a.2.2
  | .args _ _ _, .anil, a, _ => a.1 = [] ∧ a.2.1 = []
  | .args _ _ _, .acons, a, as =>
      a.1 = (as ⟨0, lt0⟩).1 :: (as ⟨1, lt1⟩).1 ∧ a.2.1 = (as ⟨0, lt0⟩).2.1 :: (as ⟨1, lt1⟩).2.1 ∧
      (as ⟨0, lt0⟩).2.2 = a.2.2 ∧ (as ⟨1, lt1⟩).2.2 = a.2.2
  | .reqs _ _ _ _, .rcons r τ _, _, as => as ⟨0, lt0⟩ = (r, τ, [])
  | .reqs _ _ _ _, .rconv r τ' _ _ _, _, as => as ⟨0, lt0⟩ = (r, τ', [])
  | .step _ _ _, .assign, a, as =>
      a.2.1 = .assign a.1 (as ⟨0, lt0⟩).1 ∧ (as ⟨0, lt0⟩).2.1 = a.2.2 ∧ (as ⟨0, lt0⟩).2.2 = []
  | .step _ _ _, .sIte, a, as =>
      a.2.1 = .ite (as ⟨0, lt0⟩).1 a.1 (as ⟨1, lt1⟩).1 a.1 (as ⟨2, lt2⟩).1 ∧
      (as ⟨0, lt0⟩).2.1 = .atom S.bool ∧ (as ⟨1, lt1⟩).2.1 = a.2.2 ∧ (as ⟨2, lt2⟩).2.1 = a.2.2 ∧
      (as ⟨0, lt0⟩).2.2 = [] ∧ (as ⟨1, lt1⟩).2.2 = (guards (as ⟨0, lt0⟩).1).1 ∧
      (as ⟨2, lt2⟩).2.2 = (guards (as ⟨0, lt0⟩).1).2
  | .body _ _ _, .decl σ x, a, as =>
      a.1 = .decl σ x (as ⟨0, lt0⟩).1 (as ⟨1, lt1⟩).1 ∧ (as ⟨0, lt0⟩).2.1 = σ ∧
      (as ⟨0, lt0⟩).2.2 = [] ∧ (as ⟨1, lt1⟩).2 = a.2
  | .body _ _ _, .ret, a, as =>
      a.1 = .ret (as ⟨0, lt0⟩).1 ∧ (as ⟨0, lt0⟩).2.1 = a.2 ∧ (as ⟨0, lt0⟩).2.2 = []
  | .body _ _ _, .branch, a, as =>
      a.1 = .ite (as ⟨0, lt0⟩).1 (as ⟨1, lt1⟩).1 (as ⟨2, lt2⟩).1 ∧
      (as ⟨0, lt0⟩).2.1 = .atom S.bool ∧ (as ⟨1, lt1⟩).2.1 = a.2 ∧ (as ⟨2, lt2⟩).2.1 = a.2 ∧
      (as ⟨0, lt0⟩).2.2 = [] ∧ (as ⟨1, lt1⟩).2.2 = (guards (as ⟨0, lt0⟩).1).1 ∧
      (as ⟨2, lt2⟩).2.2 = (guards (as ⟨0, lt0⟩).1).2
  | .body _ _ Γ, .loop i n x _ _, a, as =>
      a.1 = .loop i n (as ⟨0, lt0⟩).2.1 x ∧ (as ⟨0, lt0⟩).1 = x ∧ (as ⟨0, lt0⟩).2.2 = a.2 ∧
      Γ.lookup x = some a.2
  | .dcl _ _, .fn τ _ _ B, _, as => as ⟨0, lt0⟩ = (B, τ)
  | .dcl _ _, .tmpl _ Qs τ _ _ B, _, as => as ⟨0, lt0⟩ = (B, τ) ∧ ∀ Q ∈ Qs, Q.Shaped
  | .dcl _ _, .strct _ _ τ _ B, _, as => as ⟨0, lt0⟩ = (B, τ)
  | .dcl _ _, .strctT _ Qs _ _ τ _ B, _, as => as ⟨0, lt0⟩ = (B, τ) ∧ ∀ Q ∈ Qs, Q.Shaped
  | _, _, _, _ => True

/-- FJlt's typed signature: the refinement of `fsig` by `Ann` and `Ok`. -/
abbrev tsig (S : Atoms) : Sig := Sig.refine (Sg := fsig S) Ann Ok

/-- The evaluation of the rules on `tsig`: that of `fsig`. -/
abbrev tsrc (Pf : List (Decl S)) : Source (tsig S) := Source.refine Ann Ok (fsrc Pf)

/-! ## The domain and the range -/

/-- What every environment of the domain holds at a point with the
declarations `P` before it and the records `DR` in scope, at the types `θ`:
the declarations are the program's, with their totality (`Hyp`), and the
constraints of the records hold by their meaning and are shaped. -/
structure Base (Pf P : List (Decl S)) (DR : List (Constr S × TVar)) (θ : TSubst S) : Prop where
  hyp : Hyp Pf P
  sem : ∀ Q a, (Q, a) ∈ DR → Sem Pf (Q.subst θ)
  shp : ∀ Q a, (Q, a) ∈ DR → Q.Shaped

/-- The domain: with a context, the variables agree with it at `θ`; at an
expression and the arguments, the divisors of the guards are safe. -/
def dom (Pf : List (Decl S)) : (tsig S).Srt → FEnv S → Prop
  | ⟨.expr P DR Γ, a⟩, E => Base Pf P DR E.1 ∧ Agree Pf E.2 (Γ.substC E.1) ∧ GOK3 Pf E.1 E.2 a.2.2
  | ⟨.args P DR Γ, a⟩, E => Base Pf P DR E.1 ∧ Agree Pf E.2 (Γ.substC E.1) ∧ GOK3 Pf E.1 E.2 a.2.2
  | ⟨.ent P DR _, _⟩, E => Base Pf P DR E.1
  | ⟨.ents P DR _, _⟩, E => Base Pf P DR E.1
  | ⟨.reqs P DR _ _, _⟩, E => Base Pf P DR E.1
  | ⟨.step P DR Γ, _⟩, E => Base Pf P DR E.1 ∧ Agree Pf E.2 (Γ.substC E.1)
  | ⟨.body P DR Γ, _⟩, E => Base Pf P DR E.1 ∧ Agree Pf E.2 (Γ.substC E.1)
  | ⟨.dcl P _, _⟩, _ => Hyp Pf P
  | ⟨.prog P, _⟩, _ => Hyp Pf P

/-- The range: at an expression, a value of its type that is the rules'
value of the annotated expression and its only one (the invariant of
`prog3_e`); so at the arguments, a step and a body; at a record, that its
constraint holds by its meaning; at the required expressions, what the
meaning of a `requires` asks of them; at a declaration, its totality. -/
def rng (Pf : List (Decl S)) : (s : (tsig S).Srt) → FEnv S → (tsrc Pf).Val s → Prop
  | ⟨.expr .., a⟩, E, v => VTy Pf (v : Value S) (a.2.1.subst E.1) ∧ Eval Pf E.2 (a.1.subst E.1) v ∧
      ∀ v', Eval Pf E.2 (a.1.subst E.1) v' → v' = v
  | ⟨.args .., a⟩, E, vs => VTys Pf (vs : List (Value S)) (Ty.substL E.1 a.2.1) ∧
      EU Pf E.2 (Expr.substL E.1 a.1) vs
  | ⟨.ent _ _ Q, _⟩, E, _ => Sem Pf (Q.subst E.1)
  | ⟨.ents _ _ Qs, _⟩, E, _ => ∀ Q ∈ Qs, Sem Pf (Q.subst E.1)
  | ⟨.reqs _ _ ps rs, _⟩, E, _ => ∀ r ∈ rs, ∀ vs, VTys Pf vs ((ps.map (Param.subst E.1)).map Param.ty) →
      ∃ v, Eval Pf (bindParams (ps.map (Param.subst E.1)) vs) (r.expr.subst E.1) v ∧
        VTy Pf ((r.subst E.1).out v) (r.ty.subst E.1) ∧
        ∀ v', Eval Pf (bindParams (ps.map (Param.subst E.1)) vs) (r.expr.subst E.1) v' → v' = v
  | ⟨.step .., a⟩, E, v => VTy Pf (v : Value S) (a.2.2.subst E.1) ∧ EStep Pf E.2 (a.2.1.subst E.1) v ∧
      ∀ v', EStep Pf E.2 (a.2.1.subst E.1) v' → v' = v
  | ⟨.body .., a⟩, E, v => VTy Pf (v : Value S) (a.2.subst E.1) ∧ EBody Pf E.2 (a.1.subst E.1) v ∧
      ∀ v', EBody Pf E.2 (a.1.subst E.1) v' → v' = v
  | ⟨.dcl _ d, _⟩, _, _ => TotalT Pf d
  | ⟨.prog _, _⟩, _, _ => True

/-- Defined on `dom`, with a value in `rng`. -/
abbrev DF (Pf : List (Decl S)) := Defined (Src := tsrc Pf) (dom Pf) (rng Pf)

variable {Pf : List (Decl S)}

/-! ## Each form preserves definedness -/

/-- An annotation of an expression. -/
abbrev EA (S : Atoms) := Expr S × Ty S × List (Expr S)

/-- **The unary operator**, the form at which definedness fails on `fsig`
(`df_un_fails`): its part has a value of an atom. -/
theorem df_un {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (u : S.USym)
    (a a0 : EA S) (ms : Fin 1 → FEnv S → Value S → Prop)
    (h : a.1 = .un u a0.1 ∧ a0.2.2 = a.2.2 ∧
      ∃ b₁ b, S.unTy u b₁ = some b ∧ a.2.1 = .atom b ∧ a0.2.1 = .atom b₁)
    (h0 : DF Pf ⟨.expr P DR Γ, a0⟩ (ms ⟨0, lt0⟩)) :
    DF Pf ⟨.expr P DR Γ, a⟩ (strict (unOp u) ms) := by
  obtain ⟨e, τ, G⟩ := a
  obtain ⟨e0, τ0, G0⟩ := a0
  obtain ⟨he, hG, b₁, b, hu, hτ, hτ0⟩ := h
  simp only at he hG hτ hτ0
  subst he hτ hG hτ0
  intro E hE
  obtain ⟨v, hv, hvt, hev, hvu⟩ := h0 E hE
  simp only [Ty.subst] at hvt
  obtain ⟨c, rfl, hc⟩ := vty_atom hvt
  refine ⟨.atom (S.unFn u c), ⟨fun _ => .atom c, fun j => ?_, rfl⟩, ?_, ?_, ?_⟩
  · match j with
    | ⟨0, _⟩ => exact hv
  · simp only [Ty.subst]; exact .atom (S.unTy_ok _ _ _ (hc ▸ hu))
  · simp only [Expr.subst]; exact .E_Un hev rfl
  · intro v' h'
    simp only [Expr.subst] at h'
    cases h' with
    | E_Un h1 hw =>
      have e := hvu _ h1; injection e with e; subst e hw; rfl

theorem df_var {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (x : Name)
    (a : EA S) (h : a.1 = .var x ∧ Γ.lookup x = some a.2.1) :
    DF Pf ⟨.expr P DR Γ, a⟩ (fun E v => E.2.lookup x = some v) := by
  obtain ⟨e, τ, G⟩ := a
  obtain ⟨he, hl⟩ := h
  simp only at he hl
  subst he
  intro E ⟨_, hA, _⟩
  obtain ⟨v, hv, hvt⟩ := hA _ _ (lookup_substC hl)
  refine ⟨v, hv, hvt, by simp only [Expr.subst]; exact .E_Var hv, fun v' h' => ?_⟩
  simp only [Expr.subst] at h'
  cases h' with
  | E_Var hl' => rw [hv] at hl'; exact (Option.some.inj hl').symm

theorem df_const {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (c : S.V)
    (a : EA S) (h : (a.1 = .const c ∧ a.2.1 = .atom (S.atomOf c)) ∨
      (∃ C σs b, a.1 = .cid C σs b ∧ c = S.ofBool b ∧ a.2.1 = .atom S.bool)) :
    DF Pf ⟨.expr P DR Γ, a⟩ (fun _ v => v = .atom c) := by
  obtain ⟨e, τ, G⟩ := a
  intro E _
  rcases h with ⟨he, hτ⟩ | ⟨C, σs, b, he, rfl, hτ⟩
  · simp only at he hτ
    subst he hτ
    refine ⟨_, rfl, .atom rfl, by simp only [Expr.subst]; exact .E_Const, fun v' h' => ?_⟩
    simp only [Expr.subst] at h'
    cases h'; rfl
  · simp only at he hτ
    subst he hτ
    refine ⟨_, rfl, .atom (S.ofBool_bool _), by simp only [Expr.subst]; exact .E_Cid,
      fun v' h' => ?_⟩
    simp only [Expr.subst] at h'
    cases h'; rfl

theorem df_bin {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (o : S.BSym)
    (a a0 a1 : EA S) (ms : Fin 2 → FEnv S → Value S → Prop)
    (h : a.1 = .bin o a0.1 a1.1 ∧ a0.2.2 = a.2.2 ∧ a1.2.2 = a.2.2 ∧
      ∃ b₁ b₂ b, S.binTy o b₁ b₂ = some b ∧ a.2.1 = .atom b ∧ a0.2.1 = .atom b₁ ∧ a1.2.1 = .atom b₂)
    (h0 : DF Pf ⟨.expr P DR Γ, a0⟩ (ms ⟨0, lt0⟩)) (h1 : DF Pf ⟨.expr P DR Γ, a1⟩ (ms ⟨1, lt1⟩)) :
    DF Pf ⟨.expr P DR Γ, a⟩ (strict (binOp o) ms) := by
  obtain ⟨e, τ, G⟩ := a
  obtain ⟨e0, τ0, G0⟩ := a0
  obtain ⟨e1, τ1, G1⟩ := a1
  obtain ⟨he, hG0, hG1, b₁, b₂, b, hb, hτ, hτ0, hτ1⟩ := h
  simp only at he hG0 hG1 hτ hτ0 hτ1
  subst he hτ hG0 hG1 hτ0 hτ1
  intro E hE
  obtain ⟨v₁, hv₁, hvt₁, hev₁, hu₁⟩ := h0 E hE
  obtain ⟨v₂, hv₂, hvt₂, hev₂, hu₂⟩ := h1 E hE
  simp only [Ty.subst] at hvt₁ hvt₂
  obtain ⟨c₁, rfl, hc₁⟩ := vty_atom hvt₁
  obtain ⟨c₂, rfl, hc₂⟩ := vty_atom hvt₂
  refine ⟨.atom (S.binFn o c₁ c₂), ⟨two (.atom c₁) (.atom c₂), fin2_all hv₁ hv₂, rfl⟩, ?_, ?_, ?_⟩
  · simp only [Ty.subst]; exact .atom (S.binTy_ok _ _ _ _ (hc₁ ▸ hc₂ ▸ hb))
  · simp only [Expr.subst]; exact .E_Op hev₁ hev₂ rfl
  · intro v' h'
    simp only [Expr.subst] at h'
    cases h' with
    | E_Op h1 h2 hv =>
      have e₁ := hu₁ _ h1; have e₂ := hu₂ _ h2
      injection e₁ with e₁; injection e₂ with e₂; subst e₁ e₂ hv; rfl

theorem df_div {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (o : S.PSym)
    (a a0 a1 : EA S) (ms : Fin 2 → FEnv S → Value S → Prop)
    (h : a.1 = .pbin o a0.1 a1.1 ∧ a0.2.2 = a.2.2 ∧ a1.2.2 = a.2.2 ∧ a1.1 ∈ a.2.2 ∧
      ∃ b₁ b₂ b, S.pbinTy o b₁ b₂ = some b ∧ a.2.1 = .atom b ∧ a0.2.1 = .atom b₁ ∧ a1.2.1 = .atom b₂)
    (h0 : DF Pf ⟨.expr P DR Γ, a0⟩ (ms ⟨0, lt0⟩)) (h1 : DF Pf ⟨.expr P DR Γ, a1⟩ (ms ⟨1, lt1⟩)) :
    DF Pf ⟨.expr P DR Γ, a⟩ (strict (pbinOp o) ms) := by
  obtain ⟨e, τ, G⟩ := a
  obtain ⟨e0, τ0, G0⟩ := a0
  obtain ⟨e1, τ1, G1⟩ := a1
  obtain ⟨he, hG0, hG1, hdG, b₁, b₂, b, hb, hτ, hτ0, hτ1⟩ := h
  simp only at he hG0 hG1 hdG hτ hτ0 hτ1
  subst he hτ hG0 hG1 hτ0 hτ1
  intro E hE
  obtain ⟨v₁, hv₁, hvt₁, hev₁, hu₁⟩ := h0 E hE
  obtain ⟨v₂, hv₂, hvt₂, hev₂, hu₂⟩ := h1 E hE
  simp only [Ty.subst] at hvt₁ hvt₂
  obtain ⟨c₁, rfl, hc₁⟩ := vty_atom hvt₁
  obtain ⟨c₂, rfl, hc₂⟩ := vty_atom hvt₂
  obtain ⟨t, z, y, g, hz, hy, hbin⟩ := hE.2.2 _ hdG
  have ey := hu₂ _ hy
  injection ey with ey
  subst ey
  have hs := S.pbin_guard _ t z g c₁ y _ hz hbin (hc₁ ▸ hc₂ ▸ hb)
  obtain ⟨r, hr⟩ := Option.isSome_iff_exists.1 hs
  refine ⟨.atom r, ⟨two (.atom c₁) (.atom y), fin2_all hv₁ hv₂, by change (S.pbinFn o c₁ y).map Value.atom = _; rw [hr]; rfl⟩, ?_, ?_, ?_⟩
  · simp only [Ty.subst]; exact .atom (S.pbinTy_ok _ _ _ _ _ (hc₁ ▸ hc₂ ▸ hb) hr)
  · simp only [Expr.subst]; exact .E_Div hev₁ hev₂ hr
  · intro v' h'
    simp only [Expr.subst] at h'
    cases h' with
    | E_Div h1 h2 hr' =>
      have e₁ := hu₁ _ h1; have e₂ := hu₂ _ h2
      injection e₁ with e₁; injection e₂ with e₂; subst e₁ e₂
      rw [hr] at hr'; cases hr'; rfl

theorem df_cond {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S}
    (a a0 a1 a2 : EA S) (ms : Fin 3 → FEnv S → Value S → Prop)
    (h : a.1 = .cond a0.1 a1.1 a2.1 ∧ a0.2.1 = .atom S.bool ∧ a1.2.1 = a.2.1 ∧ a2.2.1 = a.2.1 ∧
      a0.2.2 = a.2.2 ∧ a1.2.2 = (guards a0.1).1 ++ a.2.2 ∧ a2.2.2 = (guards a0.1).2 ++ a.2.2)
    (h0 : DF Pf ⟨.expr P DR Γ, a0⟩ (ms ⟨0, lt0⟩)) (h1 : DF Pf ⟨.expr P DR Γ, a1⟩ (ms ⟨1, lt1⟩))
    (h2 : DF Pf ⟨.expr P DR Γ, a2⟩ (ms ⟨2, lt2⟩)) :
    DF Pf ⟨.expr P DR Γ, a⟩ (condRule (ms ⟨0, lt0⟩) (ms ⟨1, lt1⟩) (ms ⟨2, lt2⟩)) := by
  obtain ⟨e, τ, G⟩ := a
  obtain ⟨e0, τ0, G0⟩ := a0
  obtain ⟨e1, τ1, G1⟩ := a1
  obtain ⟨e2, τ2, G2⟩ := a2
  obtain ⟨he, hτ0, hτ1, hτ2, hG0, hG1, hG2⟩ := h
  simp only at he hτ0 hτ1 hτ2 hG0 hG1 hG2
  subst he hτ0 hτ1 hτ2 hG0 hG1 hG2
  intro E hE
  obtain ⟨hB, hA, hG⟩ := hE
  obtain ⟨v₀, hv₀, hvt₀, hev₀, hu₀⟩ := h0 E ⟨hB, hA, hG⟩
  simp only [Ty.subst] at hvt₀
  obtain ⟨c₀, rfl, hc₀⟩ := vty_atom hvt₀
  rcases S.bool_cases c₀ hc₀ with rfl | rfl
  · obtain ⟨v, hv, hvt, hev, hu⟩ := h1 E ⟨hB, hA, gok3_then hev₀ hG⟩
    refine ⟨v, .inl ⟨hv₀, hv⟩, hvt, by simp only [Expr.subst]; exact .E_True hev₀ hev,
      fun v' h' => ?_⟩
    simp only [Expr.subst] at h'
    cases h' with
    | E_True _ h1 => exact hu _ h1
    | E_False h0 _ =>
      have e := hu₀ _ h0; injection e with e; exact absurd e.symm S.tt_ne_ff
  · obtain ⟨v, hv, hvt, hev, hu⟩ := h2 E ⟨hB, hA, gok3_else hev₀ hG⟩
    refine ⟨v, .inr ⟨hv₀, hv⟩, hvt, by simp only [Expr.subst]; exact .E_False hev₀ hev,
      fun v' h' => ?_⟩
    simp only [Expr.subst] at h'
    cases h' with
    | E_True h0 _ =>
      have e := hu₀ _ h0; injection e with e; exact absurd e S.tt_ne_ff
    | E_False _ h2 => exact hu _ h2

theorem df_cast {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (τ' τc : Ty S)
    (hc : Casts τ' τc) (a a0 : EA S) (ms : Fin 1 → FEnv S → Value S → Prop)
    (h : a.1 = .cast τc a0.1 ∧ a.2.1 = τc ∧ a0.2.1 = τ' ∧ a0.2.2 = a.2.2)
    (h0 : DF Pf ⟨.expr P DR Γ, a0⟩ (ms ⟨0, lt0⟩)) :
    DF Pf ⟨.expr P DR Γ, a⟩ (fun E v =>
      ∃ v₀, ms ⟨0, lt0⟩ E v₀ ∧ VTy Pf v₀ (τ'.subst E.1) ∧ v = v₀.conv (τc.subst E.1)) := by
  obtain ⟨e, τ, G⟩ := a
  obtain ⟨e0, τ0, G0⟩ := a0
  obtain ⟨he, hτ, hτ0, hG0⟩ := h
  simp only at he hτ hτ0 hG0
  subst he hτ hτ0 hG0
  intro E hE
  obtain ⟨v, hv, hvt, hev, hvu⟩ := h0 E hE
  refine ⟨_, ⟨v, hv, hvt, rfl⟩, vty_conv hvt (hc.subst E.1),
    by simp only [Expr.subst]; exact .E_Cast hev rfl, fun v' h' => ?_⟩
  simp only [Expr.subst] at h'
  cases h' with
  | E_Cast h1 hw => rw [hw, hvu _ h1]

/-- An annotation of the arguments. -/
abbrev AA (S : Atoms) := List (Expr S) × List (Ty S) × List (Expr S)

theorem df_anil {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (a : AA S)
    (h : a.1 = [] ∧ a.2.1 = []) :
    DF Pf ⟨.args P DR Γ, a⟩ (fun _ vs => vs = []) := by
  obtain ⟨es, τs, G⟩ := a
  obtain ⟨he, hτ⟩ := h
  simp only at he hτ
  subst he hτ
  intro E _
  exact ⟨[], rfl, .nil, .nil⟩

theorem df_acons {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (a a1 : AA S)
    (a0 : EA S) (m0 : FEnv S → Value S → Prop) (m1 : FEnv S → List (Value S) → Prop)
    (h : a.1 = a0.1 :: a1.1 ∧ a.2.1 = a0.2.1 :: a1.2.1 ∧ a0.2.2 = a.2.2 ∧ a1.2.2 = a.2.2)
    (h0 : DF Pf ⟨.expr P DR Γ, a0⟩ m0) (h1 : DF Pf ⟨.args P DR Γ, a1⟩ m1) :
    DF Pf ⟨.args P DR Γ, a⟩ (fun E vs => ∃ v vs', m0 E v ∧ m1 E vs' ∧ vs = v :: vs') := by
  obtain ⟨es, τs, G⟩ := a
  obtain ⟨e0, τ0, G0⟩ := a0
  obtain ⟨es1, τs1, G1⟩ := a1
  obtain ⟨he, hτ, hG0, hG1⟩ := h
  simp only at he hτ hG0 hG1
  subst he hτ hG0 hG1
  intro E hE
  obtain ⟨v, hv, hvt, hev, hu⟩ := h0 E hE
  obtain ⟨vs, hvs, hvts, hE'⟩ := h1 E hE
  exact ⟨v :: vs, ⟨v, vs, hv, hvs, rfl⟩, .cons hvt hvts, .cons hev hu hE'⟩

theorem df_agg {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (a : EA S)
    (a0 : AA S) (m0 : FEnv S → List (Value S) → Prop)
    (h : a0.2.2 = a.2.2 ∧
      ((∃ O fs c, Decl.struct none O fs c ∈ P ∧ a.1 = .agg (.str O) a0.1 ∧
          a.2.1 = .str O ∧ a0.2.1 = fs.map Prod.fst) ∨
       (∃ O σs αs Qs fs c, Decl.struct (some ⟨αs, Qs⟩) O fs c ∈ P ∧ σs.length = αs.length ∧
          a.1 = .agg (.app O σs) a0.1 ∧ a.2.1 = .app O σs ∧
          a0.2.1 = fs.map (fun f => f.1.subst (TSubst.mk αs σs)))))
    (h0 : DF Pf ⟨.args P DR Γ, a0⟩ m0) :
    DF Pf ⟨.expr P DR Γ, a⟩ (fun E v => ∃ vs, m0 E vs ∧ v = .tuple vs) := by
  obtain ⟨e, τ, G⟩ := a
  obtain ⟨es, τs, G0⟩ := a0
  obtain ⟨hG0, h⟩ := h
  simp only at hG0
  subst hG0
  intro E hE
  have H := hE.1.hyp
  obtain ⟨vs, hm0, hvs, hEU⟩ := h0 E hE
  rcases h with ⟨O, fs, c, hm, he, hτ, hτs⟩ | ⟨O, σs, αs, Qs, fs, c, hm, hlen, he, hτ, hτs⟩
  · simp only at he hτ hτs
    subst he hτ hτs
    obtain ⟨_, hfw, _⟩ := wf_struct H.wf (H.sub _ hm)
    rw [Ty.substL_eq, closed_fields E.1 hfw] at hvs
    refine ⟨_, ⟨vs, hm0, rfl⟩, by simp only [Ty.subst]; exact .tuple (H.sub _ hm) hvs,
      by simp only [Expr.subst]; exact .E_Agg hEU.args, fun v' h' => ?_⟩
    simp only [Expr.subst] at h'
    cases h' with
    | E_Agg ha' => rw [hEU.uniq ha']
  · simp only at he hτ hτs
    subst he hτ hτs
    obtain ⟨_, _, hfw, _⟩ := wf_struct_t H.wf (H.sub _ hm)
    rw [fields_comp E.1 hlen hfw] at hvs
    refine ⟨_, ⟨vs, hm0, rfl⟩, ?_, by simp only [Expr.subst]; exact .E_Agg hEU.args,
      fun v' h' => ?_⟩
    · simp only [Ty.subst, Ty.substL_eq]
      exact .tupleApp (H.sub _ hm) (by simpa using hlen) hvs
    · simp only [Expr.subst] at h'
      cases h' with
      | E_Agg ha' => rw [hEU.uniq ha']

theorem df_mem {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (O : Name)
    (fs : List (Ty S × Name)) (c : Option (CallOp S)) (y : Name) (τc : Ty S)
    (hd : Decl.struct none O fs c ∈ P) (hf : fieldTy fs y = some τc)
    (a a0 : EA S) (m0 : FEnv S → Value S → Prop)
    (h : a.1 = .mem (.str O) a0.1 y ∧ a.2.1 = τc ∧ a0.2.1 = .str O ∧ a0.2.2 = a.2.2)
    (h0 : DF Pf ⟨.expr P DR Γ, a0⟩ m0) :
    DF Pf ⟨.expr P DR Γ, a⟩ (memRule Pf (.str O) y m0) := by
  obtain ⟨e, τ, G⟩ := a
  obtain ⟨e0, τ0, G0⟩ := a0
  obtain ⟨he, hτ, hτ0, hG0⟩ := h
  simp only at he hτ hτ0 hG0
  subst he hτ hτ0 hG0
  intro E hE
  have H := hE.1.hyp
  obtain ⟨v₀, hv₀, hvt₀, hev₀, hu₀⟩ := h0 E hE
  simp only [Ty.subst] at hvt₀
  obtain ⟨vs, fs', c', rfl, hm', hvs⟩ := vty_str hvt₀
  obtain ⟨_, rfl, _⟩ := H.uniq.struct (H.sub _ hd) hm'
  obtain ⟨_, hfw, _⟩ := wf_struct H.wf (H.sub _ hd)
  obtain ⟨k, w, hk, hw, hwt⟩ := field_val hf hvs
  refine ⟨w, ⟨vs, O, none, fs, c, k, hv₀, rfl, H.sub _ hd, hk, hw⟩, ?_, ?_, ?_⟩
  · rw [Ty.subst_closed E.1 (hfw _ (fieldTy_mem hf))]; exact hwt
  · simp only [Expr.subst, Ty.subst]; exact .E_Mem hev₀ rfl (H.sub _ hd) hk hw
  · intro v' h'
    simp only [Expr.subst, Ty.subst] at h'
    cases h' with
    | E_Mem he' hO hm'' hk' hw' =>
      have e1 := hu₀ _ he'; injection e1 with e1; subst e1
      simp only [Ty.head, Option.some.injEq] at hO; subst hO
      obtain ⟨_, rfl, _⟩ := H.uniq.struct hm'' (H.sub _ hd)
      rw [hk] at hk'; cases hk'
      rw [hw] at hw'; exact (Option.some.inj hw').symm

theorem df_memUse {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (O : Name)
    (σs : List (Ty S)) (hd : Header S) (fs : List (Ty S × Name)) (c : Option (CallOp S))
    (y : Name) (τc : Ty S) (hm : Decl.struct (some hd) O fs c ∈ P) (hf : fieldTy fs y = some τc)
    (a a0 : EA S) (m0 : FEnv S → Value S → Prop)
    (h : a.1 = .mem (.app O σs) a0.1 y ∧ a.2.1 = τc.subst (TSubst.mk hd.params σs) ∧
      a0.2.1 = .app O σs ∧ a0.2.2 = a.2.2)
    (h0 : DF Pf ⟨.expr P DR Γ, a0⟩ m0) :
    DF Pf ⟨.expr P DR Γ, a⟩ (memRule Pf (.app O σs) y m0) := by
  obtain ⟨e, τ, G⟩ := a
  obtain ⟨e0, τ0, G0⟩ := a0
  obtain ⟨he, hτ, hτ0, hG0⟩ := h
  simp only at he hτ hτ0 hG0
  subst he hτ hτ0 hG0
  intro E hE
  have H := hE.1.hyp
  obtain ⟨v₀, hv₀, hvt₀, hev₀, hu₀⟩ := h0 E hE
  simp only [Ty.subst, Ty.substL_eq] at hvt₀
  obtain ⟨vs, hd', fs', c', rfl, hm', hl', hvs⟩ := vty_app hvt₀
  obtain ⟨hh, rfl, _⟩ := H.uniq.struct (H.sub _ hm) hm'
  cases hh
  obtain ⟨_, _, hfw, _⟩ := wf_struct_t H.wf (H.sub _ hm)
  have hlen : σs.length = hd.params.length := by simpa using hl'
  have hf' : fieldTy (fs.map fun f => (f.1.subst (TSubst.mk hd.params (σs.map (Ty.subst E.1))), f.2)) y
      = some (τc.subst (TSubst.mk hd.params (σs.map (Ty.subst E.1)))) := by
    rw [fieldTy_map, hf]; rfl
  obtain ⟨k, w, hk, hw, hwt⟩ := field_val hf' hvs
  rw [fieldIdx_map] at hk
  refine ⟨w, ⟨vs, O, some hd, fs, c, k, hv₀, rfl, H.sub _ hm, hk, hw⟩, ?_, ?_, ?_⟩
  · rw [Ty.subst_comp E.1 hlen (hfw _ (fieldTy_mem hf))]; exact hwt
  · simp only [Expr.subst]; exact .E_Mem hev₀ rfl (H.sub _ hm) hk hw
  · intro v' h'
    simp only [Expr.subst] at h'
    cases h' with
    | E_Mem he' hO hm'' hk' hw' =>
      have e1 := hu₀ _ he'; injection e1 with e1; subst e1
      simp only [Ty.subst, Ty.head, Option.some.injEq] at hO; subst hO
      obtain ⟨_, rfl, _⟩ := H.uniq.struct hm'' (H.sub _ hm)
      rw [hk] at hk'; cases hk'
      rw [hw] at hw'; exact (Option.some.inj hw').symm

theorem Base.semΔ {P : List (Decl S)} {DR : List (Constr S × TVar)} {θ : TSubst S}
    (hB : Base Pf P DR θ) : ∀ Q ∈ DR.map Prod.fst, Sem Pf (Q.subst θ) := fun Q hQ => by
  obtain ⟨⟨Q', a⟩, hm, rfl⟩ := List.mem_map.1 hQ
  exact hB.sem Q' a hm

theorem Base.shpΔ {P : List (Decl S)} {DR : List (Constr S × TVar)} {θ : TSubst S}
    (hB : Base Pf P DR θ) : ∀ Q ∈ DR.map Prod.fst, Q.Shaped := fun Q hQ => by
  obtain ⟨⟨Q', a⟩, hm, rfl⟩ := List.mem_map.1 hQ
  exact hB.shp Q' a hm

theorem df_call {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (f : Name)
    (ps : List (Param S)) (B : Body S) (τc : Ty S) (hm : Decl.func none τc f ps B ∈ P)
    (a : EA S) (a0 : AA S) (m0 : FEnv S → List (Value S) → Prop)
    (h : a.1 = .call f (ps.map Param.ty) a0.1 ∧ a.2.1 = τc ∧ a0.2.1 = ps.map Param.ty ∧
      a0.2.2 = a.2.2)
    (h0 : DF Pf ⟨.args P DR Γ, a0⟩ m0) :
    DF Pf ⟨.expr P DR Γ, a⟩ (fun E v =>
      ∃ vs, m0 E vs ∧ VTys Pf vs (ps.map Param.ty) ∧ EBody Pf (bindParams ps vs) B v) := by
  obtain ⟨e, τ, G⟩ := a
  obtain ⟨es, τs, G0⟩ := a0
  obtain ⟨he, hτ, hτs, hG0⟩ := h
  simp only at he hτ hτs hG0
  subst he hτ hτs hG0
  intro E hE
  have H := hE.1.hyp
  obtain ⟨vs, hm0, hvs, hEU⟩ := h0 E hE
  obtain ⟨_, hpc, hτc⟩ := wf_func H.wf (H.sub _ hm)
  have hts' : Ty.substL E.1 (ps.map Param.ty) = ps.map Param.ty := by
    rw [Ty.substL_eq]; exact closed_map E.1 hpc
  rw [hts'] at hvs
  obtain ⟨v, hb, hvt, hu⟩ := H.total _ hm vs hvs
  refine ⟨v, ⟨vs, hm0, hvs, hb⟩, by rw [Ty.subst_closed E.1 hτc]; exact hvt, ?_⟩
  simp only [Expr.subst]
  rw [hts']
  exact ⟨.E_Call (H.sub _ hm) rfl hEU.args hb,
    call_unique H.coh (.inl ⟨_, H.sub _ hm, rfl⟩) hEU hvs hb hu⟩

theorem df_use {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (αs : List Name)
    (Qs : List (Constr S)) (ps : List (Param S)) (B : Body S) (τc : Ty S) (f : Name)
    (σs : List (Ty S)) (hm : Decl.func (some ⟨αs, Qs⟩) τc f ps B ∈ P)
    (hlen : σs.length = αs.length)
    (a : EA S) (a1 : AA S) (m0 : FEnv S → Unit → Prop) (m1 : FEnv S → List (Value S) → Prop)
    (h : a.1 = .call f (ps.map fun p => p.ty.subst (TSubst.mk αs σs)) a1.1 ∧
      a.2.1 = τc.subst (TSubst.mk αs σs) ∧
      a1.2.1 = ps.map (fun p => p.ty.subst (TSubst.mk αs σs)) ∧ a1.2.2 = a.2.2)
    (h0 : DF Pf ⟨.ents P DR (Qs.map (Constr.subst (TSubst.mk αs σs))), ()⟩ m0)
    (h1 : DF Pf ⟨.args P DR Γ, a1⟩ m1) :
    DF Pf ⟨.expr P DR Γ, a⟩ (fun E v =>
      m0 E () ∧ ∃ vs, m1 E vs ∧
        VTys Pf vs ((ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst E.1))))).map Param.ty) ∧
        (∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs (σs.map (Ty.subst E.1))))) ∧
        EBody Pf (bindParams (ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst E.1))))) vs)
          (B.subst (TSubst.mk αs (σs.map (Ty.subst E.1)))) v) := by
  obtain ⟨e, τ, G⟩ := a
  obtain ⟨es, τs, G1⟩ := a1
  obtain ⟨he, hτ, hτs, hG1⟩ := h
  simp only at he hτ hτs hG1
  subst he hτ hτs hG1
  intro E hE
  have H := hE.1.hyp
  obtain ⟨u, hu0, hQ⟩ := h0 E hE.1
  cases u
  obtain ⟨vs, hm1, hvs, hEU⟩ := h1 E hE
  obtain ⟨_, hQw, hpw, hτw⟩ := wf_template H.wf (H.sub _ hm)
  have hlen' : (σs.map (Ty.subst E.1)).length = αs.length := by simpa using hlen
  rw [targs_comp E.1 hlen hpw] at hvs
  have hsem : ∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs (σs.map (Ty.subst E.1)))) := by
    intro Q hQm
    have := hQ _ (List.mem_map.2 ⟨Q, hQm, rfl⟩)
    rwa [Constr.subst_comp E.1 hlen (hQw Q hQm)] at this
  obtain ⟨v, hb, hvt, hu⟩ := H.total _ hm (σs.map (Ty.subst E.1)) hlen' hsem vs hvs
  have hi : (Decl.func (some ⟨αs, Qs⟩) τc f ps B).inst (σs.map (Ty.subst E.1)) =
      some (.func none (τc.subst (TSubst.mk αs (σs.map (Ty.subst E.1)))) f
        (ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst E.1)))))
        (B.subst (TSubst.mk αs (σs.map (Ty.subst E.1))))) := by
    simp only [Decl.inst, Decl.subst]; simp only [hlen', ↓reduceIte]
  refine ⟨v, ⟨hu0, vs, hm1, hvs, hsem, hb⟩, by rw [Ty.subst_comp E.1 hlen hτw]; exact hvt, ?_⟩
  simp only [Expr.subst]
  rw [targs_comp E.1 hlen hpw]
  exact ⟨.E_Use (H.sub _ hm) hi rfl hEU.args hb,
    call_unique H.coh (.inr ⟨_, _, _, _, _, _, H.sub _ hm, hi, rfl⟩) hEU hvs hb hu⟩

theorem df_obj {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (O : Name)
    (fs : List (Ty S × Name)) (τc : Ty S) (ps : List (Param S)) (B : Body S)
    (hm : Decl.struct none O fs (some ⟨τc, ps, B⟩) ∈ P)
    (a a0 : EA S) (a1 : AA S) (m0 : FEnv S → Value S → Prop) (m1 : FEnv S → List (Value S) → Prop)
    (h : a.1 = .ocall (.str O) a0.1 a1.1 ∧ a.2.1 = τc ∧ a0.2.1 = .str O ∧
      a1.2.1 = ps.map Param.ty ∧ a0.2.2 = a.2.2 ∧ a1.2.2 = a.2.2)
    (h0 : DF Pf ⟨.expr P DR Γ, a0⟩ m0) (h1 : DF Pf ⟨.args P DR Γ, a1⟩ m1) :
    DF Pf ⟨.expr P DR Γ, a⟩ (fun E v =>
      ∃ ws vs, m0 E (.tuple ws) ∧ m1 E vs ∧ VTys Pf ws (fs.map Prod.fst) ∧
        VTys Pf vs (ps.map Param.ty) ∧ EBody Pf (bindParams ps vs ++ bindFields fs ws) B v) := by
  obtain ⟨e, τ, G⟩ := a
  obtain ⟨e0, τ0, G0⟩ := a0
  obtain ⟨es, τs, G1⟩ := a1
  obtain ⟨he, hτ, hτ0, hτs, hG0, hG1⟩ := h
  simp only at he hτ hτ0 hτs hG0 hG1
  subst he hτ hτ0 hτs hG0 hG1
  intro E hE
  have H := hE.1.hyp
  obtain ⟨v₀, hv₀, hvt₀, hev₀, hu₀⟩ := h0 E hE
  simp only [Ty.subst] at hvt₀
  obtain ⟨ws, fs', c', rfl, hm', hws⟩ := vty_str hvt₀
  obtain ⟨_, rfl, _⟩ := H.uniq.struct (H.sub _ hm) hm'
  obtain ⟨vs, hm1, hvs, hEU⟩ := h1 E hE
  obtain ⟨_, _, hcw⟩ := wf_struct H.wf (H.sub _ hm)
  obtain ⟨hpw, hτw⟩ := hcw _ _ _ rfl
  rw [Ty.substL_eq, closed_map E.1 hpw] at hvs
  obtain ⟨v, hb, hvt, hu⟩ := H.total _ hm ws vs hws hvs
  refine ⟨v, ⟨ws, vs, hv₀, hm1, hws, hvs, hb⟩, by rw [Ty.subst_closed E.1 hτw]; exact hvt, ?_, ?_⟩
  · simp only [Expr.subst, Ty.subst]; exact .E_Obj hev₀ (H.sub _ hm) hEU.args hb
  · intro v' h'
    simp only [Expr.subst, Ty.subst] at h'
    cases h' with
    | E_Obj he' hm'' ha' hb' =>
      have e1 := hu₀ _ he'; injection e1 with e1; subst e1
      obtain ⟨_, rfl, hc⟩ := H.uniq.struct hm'' (H.sub _ hm)
      injection hc with hc; injection hc with hτ' hps' hB'; subst hτ' hps' hB'
      obtain rfl := hEU.uniq ha'
      exact hu _ hb'

theorem df_objUse {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (O : Name)
    (σs : List (Ty S)) (αs : List Name) (Qs : List (Constr S)) (fs : List (Ty S × Name))
    (τc : Ty S) (ps : List (Param S)) (B : Body S)
    (hm : Decl.struct (some ⟨αs, Qs⟩) O fs (some ⟨τc, ps, B⟩) ∈ P) (hlen : σs.length = αs.length)
    (a a0 : EA S) (a2 : AA S) (m0 : FEnv S → Value S → Prop) (m1 : FEnv S → Unit → Prop)
    (m2 : FEnv S → List (Value S) → Prop)
    (h : a.1 = .ocall (.app O σs) a0.1 a2.1 ∧ a.2.1 = τc.subst (TSubst.mk αs σs) ∧
      a0.2.1 = .app O σs ∧ a2.2.1 = ps.map (fun p => p.ty.subst (TSubst.mk αs σs)) ∧
      a0.2.2 = a.2.2 ∧ a2.2.2 = a.2.2)
    (h0 : DF Pf ⟨.expr P DR Γ, a0⟩ m0)
    (h1 : DF Pf ⟨.ents P DR (Qs.map (Constr.subst (TSubst.mk αs σs))), ()⟩ m1)
    (h2 : DF Pf ⟨.args P DR Γ, a2⟩ m2) :
    DF Pf ⟨.expr P DR Γ, a⟩ (fun E v =>
      ∃ ws vs, m0 E (.tuple ws) ∧ m1 E () ∧ m2 E vs ∧
        VTys Pf ws ((fs.map fun f => (f.1.subst (TSubst.mk αs (σs.map (Ty.subst E.1))), f.2)).map
          Prod.fst) ∧
        VTys Pf vs ((ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst E.1))))).map Param.ty) ∧
        (∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs (σs.map (Ty.subst E.1))))) ∧
        EBody Pf (bindParams (ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst E.1))))) vs ++
            bindFields (fs.map fun f => (f.1.subst (TSubst.mk αs (σs.map (Ty.subst E.1))), f.2)) ws)
          (B.subst (TSubst.mk αs (σs.map (Ty.subst E.1)))) v) := by
  obtain ⟨e, τ, G⟩ := a
  obtain ⟨e0, τ0, G0⟩ := a0
  obtain ⟨es, τs, G2⟩ := a2
  obtain ⟨he, hτ, hτ0, hτs, hG0, hG2⟩ := h
  simp only at he hτ hτ0 hτs hG0 hG2
  subst he hτ hτ0 hτs hG0 hG2
  intro E hE
  have H := hE.1.hyp
  obtain ⟨v₀, hv₀, hvt₀, hev₀, hu₀⟩ := h0 E hE
  simp only [Ty.subst, Ty.substL_eq] at hvt₀
  obtain ⟨ws, hd', fs', c', rfl, hm', _, hws⟩ := vty_app hvt₀
  obtain ⟨hh, rfl, rfl⟩ := H.uniq.struct (H.sub _ hm) hm'
  cases hh
  obtain ⟨u, hu1, hQ⟩ := h1 E hE.1
  cases u
  obtain ⟨_, hQw, hfw, hcw⟩ := wf_struct_t H.wf (H.sub _ hm)
  obtain ⟨hpw, hτw⟩ := hcw _ _ _ rfl
  have hlen' : (σs.map (Ty.subst E.1)).length = αs.length := by simpa using hlen
  obtain ⟨vs, hm2, hvs, hEU⟩ := h2 E hE
  rw [targs_comp E.1 hlen hpw] at hvs
  have hsem : ∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs (σs.map (Ty.subst E.1)))) := by
    intro Q hQm
    have := hQ _ (List.mem_map.2 ⟨Q, hQm, rfl⟩)
    rwa [Constr.subst_comp E.1 hlen (hQw Q hQm)] at this
  obtain ⟨v, hb, hvt, hu⟩ := H.total _ hm (σs.map (Ty.subst E.1)) hlen' hsem ws vs hws hvs
  have hi : (Decl.struct (some ⟨αs, Qs⟩) O fs (some ⟨τc, ps, B⟩)).inst (σs.map (Ty.subst E.1)) =
      some (.struct none O (fs.map fun f => (f.1.subst (TSubst.mk αs (σs.map (Ty.subst E.1))), f.2))
        (some ⟨τc.subst (TSubst.mk αs (σs.map (Ty.subst E.1))),
          ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst E.1)))),
          B.subst (TSubst.mk αs (σs.map (Ty.subst E.1)))⟩)) := by
    simp only [Decl.inst, Decl.subst, Option.map, CallOp.subst]; simp only [hlen', ↓reduceIte]
  refine ⟨v, ⟨ws, vs, hv₀, hu1, hm2, hws, hvs, hsem, hb⟩,
    by rw [Ty.subst_comp E.1 hlen hτw]; exact hvt, ?_, ?_⟩
  · simp only [Expr.subst, Ty.subst, Ty.substL_eq]
    exact .E_ObjUse hev₀ (H.sub _ hm) hi hEU.args hb
  · intro v' h'
    simp only [Expr.subst, Ty.subst, Ty.substL_eq] at h'
    cases h' with
    | E_ObjUse he' hm'' hi' ha' hb' =>
      have e1 := hu₀ _ he'; injection e1 with e1; subst e1
      obtain ⟨hh, rfl, rfl⟩ := H.uniq.struct hm'' (H.sub _ hm)
      cases hh
      rw [hi] at hi'
      simp only [Option.some.injEq, Decl.struct.injEq, CallOp.mk.injEq, true_and] at hi'
      obtain ⟨rfl, rfl, rfl, rfl⟩ := hi'
      obtain rfl := hEU.uniq ha'
      exact hu _ hb'

theorem df_req {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S}
    (ps : List (Param S)) (rs : List (Req S)) (r : Expr S) (τc : Ty S) (j : Nat) (tq : Tm S)
    (hN : NTr P DR (.requires ps rs) tq) (hj : rs[j]? = some ⟨r, .sameAs, τc⟩)
    (a : EA S) (a0 : AA S) (m0 : FEnv S → List (Value S) → Prop)
    (h : a.1 = r.substVars ((ps.map Param.name).zip a0.1) ∧ a.2.1 = τc ∧
      a0.2.1 = ps.map Param.ty ∧ a0.2.2 = a.2.2)
    (h0 : DF Pf ⟨.args P DR Γ, a0⟩ m0) :
    DF Pf ⟨.expr P DR Γ, a⟩ (fun E v =>
      ∃ vs, m0 E vs ∧ VTys Pf vs ((ps.map (Param.subst E.1)).map Param.ty) ∧
        Eval Pf (bindParams (ps.map (Param.subst E.1)) vs) (r.subst E.1) v) := by
  obtain ⟨e, τ, G⟩ := a
  obtain ⟨es, τs, G0⟩ := a0
  obtain ⟨he, hτ, hτs, hG0⟩ := h
  simp only at he hτ hτs hG0
  subst he hτ hτs hG0
  intro E hE
  have hB := hE.1
  have H := hB.hyp
  have hN' := NTr.names (Δ := DR.map Prod.fst) (fun Q a h => List.mem_map_of_mem (f := Prod.fst) h) hN
  have hr := List.mem_of_getElem? hj
  obtain ⟨hnd, hsh⟩ := names_shaped H.sub H.wf hB.shpΔ hN'
  have hrs : ReqShape ps r := hsh _ hr
  obtain ⟨vs, hm0, hvs, hEU⟩ := h0 E hE
  have hlen : es.length = ps.length := by
    have := hEU.length; have := hvs.length; simp_all [Expr.substL_eq, Ty.substL_eq]
  have hsem := names_sem H.sub H.uniq H.wf hB.semΔ hN'
  simp only [Constr.subst] at hsem
  rw [Expr.substL_eq] at hEU
  rw [Ty.substL_eq, ← tys_subst] at hvs
  cases hsem with
  | requires hreq =>
    obtain ⟨v, hv, hvt, hu⟩ := hreq _ (List.mem_map.2 ⟨_, hr, rfl⟩) vs hvs
    exact ⟨v, ⟨vs, hm0, hvs, hv⟩, hvt, (req_eval hrs hnd hlen hEU).1 hv,
      fun v' h' => hu _ ((req_eval hrs hnd hlen hEU).2 h')⟩

theorem df_conv {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S}
    (ps : List (Param S)) (rs : List (Req S)) (r : Expr S) (τc : Ty S) (j : Nat) (tq : Tm S)
    (hN : NTr P DR (.requires ps rs) tq) (hj : rs[j]? = some ⟨r, .convertibleTo, τc⟩)
    (a : EA S) (a0 : AA S) (m0 : FEnv S → List (Value S) → Prop)
    (h : a.1 = .cast τc (r.substVars ((ps.map Param.name).zip a0.1)) ∧ a.2.1 = τc ∧
      a0.2.1 = ps.map Param.ty ∧ a0.2.2 = a.2.2)
    (h0 : DF Pf ⟨.args P DR Γ, a0⟩ m0) :
    DF Pf ⟨.expr P DR Γ, a⟩ (fun E v =>
      ∃ vs, m0 E vs ∧ VTys Pf vs ((ps.map (Param.subst E.1)).map Param.ty) ∧
        ∃ v₀, Eval Pf (bindParams (ps.map (Param.subst E.1)) vs) (r.subst E.1) v₀ ∧
          v = v₀.conv (τc.subst E.1)) := by
  obtain ⟨e, τ, G⟩ := a
  obtain ⟨es, τs, G0⟩ := a0
  obtain ⟨he, hτ, hτs, hG0⟩ := h
  simp only at he hτ hτs hG0
  subst he hτ hτs hG0
  intro E hE
  have hB := hE.1
  have H := hB.hyp
  have hN' := NTr.names (Δ := DR.map Prod.fst) (fun Q a h => List.mem_map_of_mem (f := Prod.fst) h) hN
  have hr := List.mem_of_getElem? hj
  obtain ⟨hnd, hsh⟩ := names_shaped H.sub H.wf hB.shpΔ hN'
  have hrs : ReqShape ps r := hsh _ hr
  obtain ⟨vs, hm0, hvs, hEU⟩ := h0 E hE
  have hlen : es.length = ps.length := by
    have := hEU.length; have := hvs.length; simp_all [Expr.substL_eq, Ty.substL_eq]
  have hsem := names_sem H.sub H.uniq H.wf hB.semΔ hN'
  simp only [Constr.subst] at hsem
  rw [Expr.substL_eq] at hEU
  rw [Ty.substL_eq, ← tys_subst] at hvs
  cases hsem with
  | requires hreq =>
    obtain ⟨v, hv, hvt, hu⟩ := hreq _ (List.mem_map.2 ⟨_, hr, rfl⟩) vs hvs
    refine ⟨_, ⟨vs, hm0, hvs, v, hv, rfl⟩, hvt, ?_, ?_⟩
    · simp only [Expr.subst]; exact .E_Cast ((req_eval hrs hnd hlen hEU).1 hv) rfl
    · intro v' h'
      simp only [Expr.subst] at h'
      cases h' with
      | E_Cast h1 hw => rw [hw, hu _ ((req_eval hrs hnd hlen hEU).2 h1)]

/-! ### Records and required expressions -/

theorem df_named {P : List (Decl S)} {DR : List (Constr S × TVar)} {Q : Constr S} (t : Tm S)
    (hN : NTr P DR Q t) : DF Pf ⟨.ent P DR Q, ()⟩ (fun _ _ => True) := by
  intro E hB
  have hN' := NTr.names (Δ := DR.map Prod.fst) (fun Q a h => List.mem_map_of_mem (f := Prod.fst) h) hN
  exact ⟨(), trivial, names_sem hB.hyp.sub hB.hyp.uniq hB.hyp.wf hB.semΔ hN'⟩

theorem df_concept {P : List (Decl S)} {DR : List (Constr S × TVar)} (C : Name) (σs : List (Ty S))
    (αs : List Name) (Qs : List (Constr S)) (hc : Decl.concept αs C Qs ∈ P)
    (hlen : σs.length = αs.length) (m0 : FEnv S → Unit → Prop)
    (h0 : DF Pf ⟨.ents P DR (Qs.map (Constr.subst (TSubst.mk αs σs))), ()⟩ m0) :
    DF Pf ⟨.ent P DR (.concept C σs), ()⟩ (fun E _ => m0 E ()) := by
  intro E hB
  have H := hB.hyp
  obtain ⟨u, hu, hQ⟩ := h0 E hB
  cases u
  refine ⟨(), hu, ?_⟩
  obtain ⟨_, hQw⟩ := wf_concept H.wf (H.sub _ hc)
  change Sem Pf (Constr.subst E.1 (.concept C σs))
  simp only [Constr.subst, Ty.substL_eq]
  refine .concept (H.sub _ hc) (by simpa using hlen) (fun Q hQm => ?_)
  have := hQ _ (List.mem_map.2 ⟨Q, hQm, rfl⟩)
  rwa [Constr.subst_comp E.1 hlen (hQw Q hQm)] at this

theorem df_ereq {P : List (Decl S)} {DR : List (Constr S × TVar)} (ps : List (Param S))
    (rs : List (Req S)) (m0 : FEnv S → Unit → Prop) (h0 : DF Pf ⟨.reqs P DR ps rs, ()⟩ m0) :
    DF Pf ⟨.ent P DR (.requires ps rs), ()⟩ (fun E _ => m0 E ()) := by
  intro E hB
  obtain ⟨u, hu, hR⟩ := h0 E hB
  cases u
  refine ⟨(), hu, ?_⟩
  change Sem Pf (Constr.subst E.1 (.requires ps rs))
  simp only [Constr.subst]
  refine .requires (fun r' hr' vs hvs => ?_)
  obtain ⟨r, hr, rfl⟩ := List.mem_map.1 hr'
  exact hR r hr vs hvs

theorem df_enil {P : List (Decl S)} {DR : List (Constr S × TVar)} :
    DF Pf ⟨.ents P DR [], ()⟩ (fun _ _ => True) :=
  fun _ _ => ⟨(), trivial, fun _ h => nomatch h⟩

theorem df_econs {P : List (Decl S)} {DR : List (Constr S × TVar)} (Q : Constr S)
    (Qs : List (Constr S)) (m0 m1 : FEnv S → Unit → Prop)
    (h0 : DF Pf ⟨.ent P DR Q, ()⟩ m0) (h1 : DF Pf ⟨.ents P DR Qs, ()⟩ m1) :
    DF Pf ⟨.ents P DR (Q :: Qs), ()⟩ (fun E _ => m0 E () ∧ m1 E ()) := by
  intro E hB
  obtain ⟨u, hu, hQ⟩ := h0 E hB
  obtain ⟨u', hu', hQs⟩ := h1 E hB
  cases u; cases u'
  refine ⟨(), ⟨hu, hu'⟩, fun Q' hQ' => ?_⟩
  rcases List.mem_cons.1 hQ' with rfl | hQ'
  · exact hQ
  · exact hQs Q' hQ'

theorem df_rnil {P : List (Decl S)} {DR : List (Constr S × TVar)} {ps : List (Param S)} :
    DF Pf ⟨.reqs P DR ps [], ()⟩ (fun _ _ => True) :=
  fun _ _ => ⟨(), trivial, fun _ h => nomatch h⟩

theorem df_rcons {P : List (Decl S)} {DR : List (Constr S × TVar)} {ps : List (Param S)}
    (r : Expr S) (τ : Ty S) (rs : List (Req S)) (m0 : FEnv S → Value S → Prop)
    (m1 : FEnv S → Unit → Prop) (a0 : EA S) (ha : a0 = (r, τ, []))
    (h0 : DF Pf ⟨.expr P DR (ctx ps), a0⟩ m0)
    (h1 : DF Pf ⟨.reqs P DR ps rs, ()⟩ m1) :
    DF Pf ⟨.reqs P DR ps (⟨r, .sameAs, τ⟩ :: rs), ()⟩ (fun E _ =>
      (∀ vs, VTys Pf vs ((ps.map (Param.subst E.1)).map Param.ty) → ∀ v,
        Eval Pf (bindParams (ps.map (Param.subst E.1)) vs) (r.subst E.1) v →
        m0 (E.1, bindParams (ps.map (Param.subst E.1)) vs) v) ∧ m1 E ()) := by
  subst ha
  intro E hB
  have hp : ∀ vs, VTys Pf vs ((ps.map (Param.subst E.1)).map Param.ty) →
      ∃ v, m0 (E.1, bindParams (ps.map (Param.subst E.1)) vs) v ∧ VTy Pf v (τ.subst E.1) ∧
        Eval Pf (bindParams (ps.map (Param.subst E.1)) vs) (r.subst E.1) v ∧
        ∀ v', Eval Pf (bindParams (ps.map (Param.subst E.1)) vs) (r.subst E.1) v' → v' = v := by
    intro vs hvs
    have hA : Agree Pf (bindParams (ps.map (Param.subst E.1)) vs) ((ctx ps).substC E.1) := by
      rw [← ctx_subst]; exact agree_params hvs
    exact h0 (E.1, _) ⟨hB, hA, gok3_nil _ _ _⟩
  obtain ⟨u, hu, hR⟩ := h1 E hB
  cases u
  refine ⟨(), ⟨fun vs hvs v hv => ?_, hu⟩, fun r' hr' vs hvs => ?_⟩
  · obtain ⟨w, hw, _, _, hwu⟩ := hp vs hvs
    rw [hwu v hv]; exact hw
  · rcases List.mem_cons.1 hr' with rfl | hr'
    · obtain ⟨w, _, hwt, hev, hwu⟩ := hp vs hvs
      exact ⟨w, hev, hwt, hwu⟩
    · exact hR r' hr' vs hvs

theorem df_rconv {P : List (Decl S)} {DR : List (Constr S × TVar)} {ps : List (Param S)}
    (r : Expr S) (τ' τ : Ty S) (rs : List (Req S)) (hc : Converts τ' τ)
    (m0 : FEnv S → Value S → Prop)
    (m1 : FEnv S → Unit → Prop) (a0 : EA S) (ha : a0 = (r, τ', []))
    (h0 : DF Pf ⟨.expr P DR (ctx ps), a0⟩ m0)
    (h1 : DF Pf ⟨.reqs P DR ps rs, ()⟩ m1) :
    DF Pf ⟨.reqs P DR ps (⟨r, .convertibleTo, τ⟩ :: rs), ()⟩ (fun E _ =>
      (∀ vs, VTys Pf vs ((ps.map (Param.subst E.1)).map Param.ty) → ∀ v,
        Eval Pf (bindParams (ps.map (Param.subst E.1)) vs) (r.subst E.1) v →
        m0 (E.1, bindParams (ps.map (Param.subst E.1)) vs) v ∧ VTy Pf v (τ'.subst E.1)) ∧
        m1 E ()) := by
  subst ha
  intro E hB
  have hp : ∀ vs, VTys Pf vs ((ps.map (Param.subst E.1)).map Param.ty) →
      ∃ v, m0 (E.1, bindParams (ps.map (Param.subst E.1)) vs) v ∧ VTy Pf v (τ'.subst E.1) ∧
        Eval Pf (bindParams (ps.map (Param.subst E.1)) vs) (r.subst E.1) v ∧
        ∀ v', Eval Pf (bindParams (ps.map (Param.subst E.1)) vs) (r.subst E.1) v' → v' = v := by
    intro vs hvs
    have hA : Agree Pf (bindParams (ps.map (Param.subst E.1)) vs) ((ctx ps).substC E.1) := by
      rw [← ctx_subst]; exact agree_params hvs
    exact h0 (E.1, _) ⟨hB, hA, gok3_nil _ _ _⟩
  obtain ⟨u, hu, hR⟩ := h1 E hB
  cases u
  refine ⟨(), ⟨fun vs hvs v hv => ?_, hu⟩, fun r' hr' vs hvs => ?_⟩
  · obtain ⟨w, hw, hwt, _, hwu⟩ := hp vs hvs
    rw [hwu v hv]; exact ⟨hw, hwt⟩
  · rcases List.mem_cons.1 hr' with rfl | hr'
    · obtain ⟨w, _, hwt, hev, hwu⟩ := hp vs hvs
      exact ⟨w, hev, vty_conv hwt (hc.subst E.1).casts, hwu⟩
    · exact hR r' hr' vs hvs

/-! ### Steps and bodies -/

theorem df_assign {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S}
    (a : Name × Step S × Ty S) (a0 : EA S) (m0 : FEnv S → Value S → Prop)
    (h : a.2.1 = .assign a.1 a0.1 ∧ a0.2.1 = a.2.2 ∧ a0.2.2 = [])
    (h0 : DF Pf ⟨.expr P DR Γ, a0⟩ m0) : DF Pf ⟨.step P DR Γ, a⟩ m0 := by
  obtain ⟨x, st, τ⟩ := a
  obtain ⟨e0, τ0, G0⟩ := a0
  obtain ⟨hs, hτ, hG⟩ := h
  simp only at hs hτ hG
  subst hs hτ hG
  intro E ⟨hB, hA⟩
  obtain ⟨v, hv, hvt, hev, hu⟩ := h0 E ⟨hB, hA, gok3_nil _ _ _⟩
  refine ⟨v, hv, hvt, by simp only [Step.subst]; exact .E_Assign hev, fun v' h' => ?_⟩
  simp only [Step.subst] at h'
  cases h' with
  | E_Assign h1 => exact hu _ h1

theorem df_sIte {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S}
    (a : Name × Step S × Ty S) (a0 a1 a2 : EA S) (ms : Fin 3 → FEnv S → Value S → Prop)
    (h : a.2.1 = .ite a0.1 a.1 a1.1 a.1 a2.1 ∧
      a0.2.1 = .atom S.bool ∧ a1.2.1 = a.2.2 ∧ a2.2.1 = a.2.2 ∧
      a0.2.2 = [] ∧ a1.2.2 = (guards a0.1).1 ∧ a2.2.2 = (guards a0.1).2)
    (h0 : DF Pf ⟨.expr P DR Γ, a0⟩ (ms ⟨0, lt0⟩)) (h1 : DF Pf ⟨.expr P DR Γ, a1⟩ (ms ⟨1, lt1⟩))
    (h2 : DF Pf ⟨.expr P DR Γ, a2⟩ (ms ⟨2, lt2⟩)) :
    DF Pf ⟨.step P DR Γ, a⟩ (condRule (ms ⟨0, lt0⟩) (ms ⟨1, lt1⟩) (ms ⟨2, lt2⟩)) := by
  obtain ⟨x, st, τ⟩ := a
  obtain ⟨e0, τ0, G0⟩ := a0
  obtain ⟨e1, τ1, G1⟩ := a1
  obtain ⟨e2, τ2, G2⟩ := a2
  obtain ⟨hs, hτ0, hτ1, hτ2, hG0, hG1, hG2⟩ := h
  simp only at hs hτ0 hτ1 hτ2 hG0 hG1 hG2
  subst hs hτ0 hτ1 hτ2 hG0 hG1 hG2
  intro E ⟨hB, hA⟩
  obtain ⟨v₀, hv₀, hvt₀, hev₀, hu₀⟩ := h0 E ⟨hB, hA, gok3_nil _ _ _⟩
  simp only [Ty.subst] at hvt₀
  obtain ⟨c₀, rfl, hc₀⟩ := vty_atom hvt₀
  rcases S.bool_cases c₀ hc₀ with rfl | rfl
  · have hG := gok3_then hev₀ (gok3_nil _ _ _)
    rw [List.append_nil] at hG
    obtain ⟨v, hv, hvt, hev, hu⟩ := h1 E ⟨hB, hA, hG⟩
    refine ⟨v, .inl ⟨hv₀, hv⟩, hvt, by simp only [Step.subst]; exact .E_StepTrue hev₀ hev,
      fun v' h' => ?_⟩
    simp only [Step.subst] at h'
    cases h' with
    | E_StepTrue _ h1 => exact hu _ h1
    | E_StepFalse h0 _ =>
      have e := hu₀ _ h0; injection e with e; exact absurd e.symm S.tt_ne_ff
  · have hG := gok3_else hev₀ (gok3_nil _ _ _)
    rw [List.append_nil] at hG
    obtain ⟨v, hv, hvt, hev, hu⟩ := h2 E ⟨hB, hA, hG⟩
    refine ⟨v, .inr ⟨hv₀, hv⟩, hvt, by simp only [Step.subst]; exact .E_StepFalse hev₀ hev,
      fun v' h' => ?_⟩
    simp only [Step.subst] at h'
    cases h' with
    | E_StepTrue h0 _ =>
      have e := hu₀ _ h0; injection e with e; exact absurd e S.tt_ne_ff
    | E_StepFalse _ h2 => exact hu _ h2

theorem df_decl {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (σ : Ty S)
    (x : Name) (a : Body S × Ty S) (a0 : EA S) (a1 : Body S × Ty S)
    (m0 m1 : FEnv S → Value S → Prop)
    (h : a.1 = .decl σ x a0.1 a1.1 ∧ a0.2.1 = σ ∧ a0.2.2 = [] ∧ a1.2 = a.2)
    (h0 : DF Pf ⟨.expr P DR Γ, a0⟩ m0) (h1 : DF Pf ⟨.body P DR ((x, σ) :: Γ), a1⟩ m1) :
    DF Pf ⟨.body P DR Γ, a⟩ (fun E w => ∃ v, m0 E v ∧ m1 (E.1, (x, v) :: E.2) w) := by
  obtain ⟨B, τ⟩ := a
  obtain ⟨e0, τ0, G0⟩ := a0
  obtain ⟨B1, τ1⟩ := a1
  obtain ⟨hb, hτ0, hG0, hτ1⟩ := h
  simp only at hb hτ0 hG0 hτ1
  subst hb hτ0 hG0 hτ1
  intro E ⟨hB, hA⟩
  obtain ⟨v, hv, hvt, hev, hu⟩ := h0 E ⟨hB, hA, gok3_nil _ _ _⟩
  obtain ⟨w, hw, hwt, hwe, hwu⟩ := h1 (E.1, (x, v) :: E.2) ⟨hB, agree_cons hA hvt⟩
  refine ⟨w, ⟨v, hv, hw⟩, hwt, by simp only [Body.subst]; exact .E_Decl hev hwe, fun v' h' => ?_⟩
  simp only [Body.subst] at h'
  cases h' with
  | E_Decl h1 h2 =>
    obtain rfl := hu _ h1
    exact hwu _ h2

theorem df_ret {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S}
    (a : Body S × Ty S) (a0 : EA S) (m0 : FEnv S → Value S → Prop)
    (h : a.1 = .ret a0.1 ∧ a0.2.1 = a.2 ∧ a0.2.2 = [])
    (h0 : DF Pf ⟨.expr P DR Γ, a0⟩ m0) : DF Pf ⟨.body P DR Γ, a⟩ m0 := by
  obtain ⟨B, τ⟩ := a
  obtain ⟨e0, τ0, G0⟩ := a0
  obtain ⟨hb, hτ, hG⟩ := h
  simp only at hb hτ hG
  subst hb hτ hG
  intro E ⟨hB, hA⟩
  obtain ⟨v, hv, hvt, hev, hu⟩ := h0 E ⟨hB, hA, gok3_nil _ _ _⟩
  refine ⟨v, hv, hvt, by simp only [Body.subst]; exact .E_Return hev, fun v' h' => ?_⟩
  simp only [Body.subst] at h'
  cases h' with
  | E_Return h1 => exact hu _ h1

theorem df_branch {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S}
    (a : Body S × Ty S) (a0 a1 a2 : EA S) (ms : Fin 3 → FEnv S → Value S → Prop)
    (h : a.1 = .ite a0.1 a1.1 a2.1 ∧
      a0.2.1 = .atom S.bool ∧ a1.2.1 = a.2 ∧ a2.2.1 = a.2 ∧
      a0.2.2 = [] ∧ a1.2.2 = (guards a0.1).1 ∧ a2.2.2 = (guards a0.1).2)
    (h0 : DF Pf ⟨.expr P DR Γ, a0⟩ (ms ⟨0, lt0⟩)) (h1 : DF Pf ⟨.expr P DR Γ, a1⟩ (ms ⟨1, lt1⟩))
    (h2 : DF Pf ⟨.expr P DR Γ, a2⟩ (ms ⟨2, lt2⟩)) :
    DF Pf ⟨.body P DR Γ, a⟩ (condRule (ms ⟨0, lt0⟩) (ms ⟨1, lt1⟩) (ms ⟨2, lt2⟩)) := by
  obtain ⟨B, τ⟩ := a
  obtain ⟨e0, τ0, G0⟩ := a0
  obtain ⟨e1, τ1, G1⟩ := a1
  obtain ⟨e2, τ2, G2⟩ := a2
  obtain ⟨hb, hτ0, hτ1, hτ2, hG0, hG1, hG2⟩ := h
  simp only at hb hτ0 hτ1 hτ2 hG0 hG1 hG2
  subst hb hτ0 hτ1 hτ2 hG0 hG1 hG2
  intro E ⟨hB, hA⟩
  obtain ⟨v₀, hv₀, hvt₀, hev₀, hu₀⟩ := h0 E ⟨hB, hA, gok3_nil _ _ _⟩
  simp only [Ty.subst] at hvt₀
  obtain ⟨c₀, rfl, hc₀⟩ := vty_atom hvt₀
  rcases S.bool_cases c₀ hc₀ with rfl | rfl
  · have hG := gok3_then hev₀ (gok3_nil _ _ _)
    rw [List.append_nil] at hG
    obtain ⟨v, hv, hvt, hev, hu⟩ := h1 E ⟨hB, hA, hG⟩
    refine ⟨v, .inl ⟨hv₀, hv⟩, hvt, by simp only [Body.subst]; exact .E_BranchTrue hev₀ hev,
      fun v' h' => ?_⟩
    simp only [Body.subst] at h'
    cases h' with
    | E_BranchTrue _ h1 => exact hu _ h1
    | E_BranchFalse h0 _ =>
      have e := hu₀ _ h0; injection e with e; exact absurd e.symm S.tt_ne_ff
  · have hG := gok3_else hev₀ (gok3_nil _ _ _)
    rw [List.append_nil] at hG
    obtain ⟨v, hv, hvt, hev, hu⟩ := h2 E ⟨hB, hA, hG⟩
    refine ⟨v, .inr ⟨hv₀, hv⟩, hvt, by simp only [Body.subst]; exact .E_BranchFalse hev₀ hev,
      fun v' h' => ?_⟩
    simp only [Body.subst] at h'
    cases h' with
    | E_BranchTrue h0 _ =>
      have e := hu₀ _ h0; injection e with e; exact absurd e S.tt_ne_ff
    | E_BranchFalse _ h2 => exact hu _ h2

theorem df_loop {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (i n x : Name)
    (hn : Γ.lookup n = some (.atom S.size)) (a : Body S × Ty S) (a0 : Name × Step S × Ty S)
    (m0 : FEnv S → Value S → Prop)
    (h : a.1 = .loop i n a0.2.1 x ∧ a0.1 = x ∧ a0.2.2 = a.2 ∧ Γ.lookup x = some a.2)
    (h0 : DF Pf ⟨.step P DR ((i, .atom S.size) :: Γ), a0⟩ m0) :
    DF Pf ⟨.body P DR Γ, a⟩ (loopRule i n x m0) := by
  obtain ⟨B, τ⟩ := a
  obtain ⟨x0, st, τ0⟩ := a0
  obtain ⟨hb, hx0, hτ0, hx⟩ := h
  simp only at hb hx0 hτ0 hx
  subst hb hx0 hτ0
  intro E ⟨hB, hA⟩
  obtain ⟨vn, hvn, hvnt⟩ := hA _ _ (lookup_substC hn)
  simp only [Ty.subst] at hvnt
  obtain ⟨c, rfl, _⟩ := vty_atom hvnt
  have hx' := lookup_substC (θ := E.1) hx
  obtain ⟨v₀, hv₀, hvt₀⟩ := hA _ _ hx'
  have step : ∀ k (v : Value S), VTy Pf v (τ0.subst E.1) →
      ∃ v', (m0 (E.1, (i, .atom (S.index k)) :: (x0, v) :: E.2) v' ∧
        EStep Pf ((i, .atom (S.index k)) :: (x0, v) :: E.2) (st.subst E.1) v' ∧
        ∀ v'', EStep Pf ((i, .atom (S.index k)) :: (x0, v) :: E.2) (st.subst E.1) v'' → v'' = v') ∧
        VTy Pf v' (τ0.subst E.1) := by
    intro k v hv
    obtain ⟨v', h1, h2, h3, h4⟩ := h0 (E.1, (i, .atom (S.index k)) :: (x0, v) :: E.2)
      ⟨hB, agree_cons (agree_set hA hx' hv) (.atom (index_size k))⟩
    exact ⟨v', ⟨h1, h3, h4⟩, h2⟩
  obtain ⟨w, hw0, hw⟩ := seq_exists (Q := fun v => VTy Pf v (τ0.subst E.1)) v₀ hvt₀ step
  refine ⟨w (S.count c), ⟨c, w, hvn, hw0 ▸ hv₀, fun k _ => (hw k).2.1, rfl⟩, (hw _).1, ?_, ?_⟩
  · simp only [Body.subst]
    exact .E_Loop hvn (hw0 ▸ hv₀) (fun k _ => (hw k).2.2.1) rfl
  · intro v' h'
    simp only [Body.subst] at h'
    cases h' with
    | E_Loop hn' hx'' hs' hv' =>
      rename_i c' w'
      rw [hvn] at hn'; cases hn'
      have key : ∀ k, k ≤ S.count c → w' k = w k := fun k hk => by
        induction k with
        | zero => rw [hv₀] at hx''; rw [hw0]; exact (Option.some.inj hx'').symm
        | succ k ih =>
          have e := ih (Nat.le_of_succ_le hk)
          have h2 := hs' k hk
          rw [e] at h2
          exact (hw k).2.2.2 _ h2
      subst hv'; exact key _ (Nat.le_refl _)

/-! ### Declarations and programs -/

theorem base_nil {P : List (Decl S)} {θ : TSubst S} (H : Hyp Pf P) : Base Pf P [] θ :=
  ⟨H, fun _ _ h => (nomatch h), fun _ _ h => (nomatch h)⟩

theorem base_zip {P : List (Decl S)} {Qs : List (Constr S)} {θ : TSubst S} (H : Hyp Pf P)
    (hsem : ∀ Q ∈ Qs, Sem Pf (Q.subst θ)) (hsh : ∀ Q ∈ Qs, Q.Shaped) :
    Base Pf P (Qs.zip (qvars 0 Qs)) θ :=
  ⟨H, fun Q _ h => hsem Q (List.of_mem_zip h).1, fun Q _ h => hsh Q (List.of_mem_zip h).1⟩

theorem df_fn {P : List (Decl S)} (τ : Ty S) (f : Name) (ps : List (Param S)) (B : Body S)
    (m0 : FEnv S → Value S → Prop) (a0 : Body S × Ty S) (ha : a0 = (B, τ))
    (h0 : DF Pf ⟨.body P [] (ctx ps), a0⟩ m0) :
    DF Pf ⟨.dcl P (.func none τ f ps B), ()⟩ (fun _ _ => ∀ vs, VTys Pf vs (ps.map Param.ty) →
      ∀ v, EBody Pf (bindParams ps vs) B v → m0 ([], bindParams ps vs) v) := by
  subst ha
  intro _ H
  have hp : ∀ vs, VTys Pf vs (ps.map Param.ty) → ∃ v, m0 ([], bindParams ps vs) v ∧
      VTy Pf v τ ∧ EBody Pf (bindParams ps vs) B v ∧
      ∀ v', EBody Pf (bindParams ps vs) B v' → v' = v := by
    intro vs hvs
    have hA : Agree Pf (bindParams ps vs) ((ctx ps).substC []) := by
      rw [substC_nil]; exact agree_params hvs
    have := h0 ([], bindParams ps vs) ⟨base_nil H, hA⟩
    obtain ⟨v, h1, h2, h3, h4⟩ := this
    simp only [Body.subst_nil, Ty.subst_nil] at h2 h3 h4
    exact ⟨v, h1, h2, h3, h4⟩
  refine ⟨(), fun vs hvs v hb => ?_, fun vs hvs => ?_⟩
  · obtain ⟨w, hw, _, _, hu⟩ := hp vs hvs
    rw [hu v hb]; exact hw
  · obtain ⟨w, _, hwt, hb, hu⟩ := hp vs hvs
    exact ⟨w, hb, hwt, hu⟩

theorem df_tmpl {P : List (Decl S)} (αs : List Name) (Qs : List (Constr S)) (τ : Ty S) (f : Name)
    (ps : List (Param S)) (B : Body S) (hsh : ∀ Q ∈ Qs, Q.Shaped)
    (m0 : FEnv S → Value S → Prop)
    (a0 : Body S × Ty S) (ha : a0 = (B, τ))
    (h0 : DF Pf ⟨.body P (Qs.zip (qvars 0 Qs)) (ctx ps), a0⟩ m0) :
    DF Pf ⟨.dcl P (.func (some ⟨αs, Qs⟩) τ f ps B), ()⟩ (fun _ _ => ∀ σs, σs.length = αs.length →
      (∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs σs))) →
      ∀ vs, VTys Pf vs ((ps.map (Param.subst (TSubst.mk αs σs))).map Param.ty) → ∀ v,
      EBody Pf (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs) (B.subst (TSubst.mk αs σs)) v →
      m0 (TSubst.mk αs σs, bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs) v) := by
  subst ha
  intro _ H
  have hp : ∀ σs, (∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs σs))) →
      ∀ vs, VTys Pf vs ((ps.map (Param.subst (TSubst.mk αs σs))).map Param.ty) →
      ∃ v, m0 (TSubst.mk αs σs, bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs) v ∧
        VTy Pf v (τ.subst (TSubst.mk αs σs)) ∧
        EBody Pf (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs) (B.subst (TSubst.mk αs σs)) v ∧
        ∀ v', EBody Pf (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs)
          (B.subst (TSubst.mk αs σs)) v' → v' = v := by
    intro σs hsem vs hvs
    have hA : Agree Pf (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs)
        ((ctx ps).substC (TSubst.mk αs σs)) := by
      rw [← ctx_subst]; exact agree_params hvs
    exact h0 (TSubst.mk αs σs, _) ⟨base_zip H hsem hsh, hA⟩
  refine ⟨(), fun σs _ hsem vs hvs v hb => ?_, fun σs _ hsem vs hvs => ?_⟩
  · obtain ⟨w, hw, _, _, hu⟩ := hp σs hsem vs hvs
    rw [hu v hb]; exact hw
  · obtain ⟨w, _, hwt, hb, hu⟩ := hp σs hsem vs hvs
    exact ⟨w, hb, hwt, hu⟩

theorem df_strct {P : List (Decl S)} (O : Name) (fs : List (Ty S × Name)) (τ : Ty S)
    (ps : List (Param S)) (B : Body S) (m0 : FEnv S → Value S → Prop)
    (a0 : Body S × Ty S) (ha : a0 = (B, τ))
    (h0 : DF Pf ⟨.body P [] (ctx ps ++ fieldCtx fs), a0⟩ m0) :
    DF Pf ⟨.dcl P (.struct none O fs (some ⟨τ, ps, B⟩)), ()⟩ (fun _ _ =>
      ∀ ws vs, VTys Pf ws (fs.map Prod.fst) → VTys Pf vs (ps.map Param.ty) → ∀ v,
        EBody Pf (bindParams ps vs ++ bindFields fs ws) B v →
        m0 ([], bindParams ps vs ++ bindFields fs ws) v) := by
  subst ha
  intro _ H
  have hp : ∀ ws vs, VTys Pf ws (fs.map Prod.fst) → VTys Pf vs (ps.map Param.ty) →
      ∃ v, m0 ([], bindParams ps vs ++ bindFields fs ws) v ∧ VTy Pf v τ ∧
        EBody Pf (bindParams ps vs ++ bindFields fs ws) B v ∧
        ∀ v', EBody Pf (bindParams ps vs ++ bindFields fs ws) B v' → v' = v := by
    intro ws vs hws hvs
    have hA : Agree Pf (bindParams ps vs ++ bindFields fs ws) ((ctx ps ++ fieldCtx fs).substC []) := by
      rw [substC_nil]; exact agree_call hvs hws
    have := h0 ([], _) ⟨base_nil H, hA⟩
    obtain ⟨v, h1, h2, h3, h4⟩ := this
    simp only [Body.subst_nil, Ty.subst_nil] at h2 h3 h4
    exact ⟨v, h1, h2, h3, h4⟩
  refine ⟨(), fun ws vs hws hvs v hb => ?_, fun ws vs hws hvs => ?_⟩
  · obtain ⟨w, hw, _, _, hu⟩ := hp ws vs hws hvs
    rw [hu v hb]; exact hw
  · obtain ⟨w, _, hwt, hb, hu⟩ := hp ws vs hws hvs
    exact ⟨w, hb, hwt, hu⟩

theorem df_strctT {P : List (Decl S)} (αs : List Name) (Qs : List (Constr S)) (O : Name)
    (fs : List (Ty S × Name)) (τ : Ty S) (ps : List (Param S)) (B : Body S)
    (hsh : ∀ Q ∈ Qs, Q.Shaped) (m0 : FEnv S → Value S → Prop)
    (a0 : Body S × Ty S) (ha : a0 = (B, τ))
    (h0 : DF Pf ⟨.body P (Qs.zip (qvars 0 Qs)) (ctx ps ++ fieldCtx fs), a0⟩ m0) :
    DF Pf ⟨.dcl P (.struct (some ⟨αs, Qs⟩) O fs (some ⟨τ, ps, B⟩)), ()⟩ (fun _ _ =>
      ∀ σs, σs.length = αs.length → (∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs σs))) →
      ∀ ws vs, VTys Pf ws ((fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)).map Prod.fst) →
      VTys Pf vs ((ps.map (Param.subst (TSubst.mk αs σs))).map Param.ty) → ∀ v,
      EBody Pf (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)) ws)
        (B.subst (TSubst.mk αs σs)) v →
      m0 (TSubst.mk αs σs, bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)) ws) v) := by
  subst ha
  intro _ H
  have hp : ∀ σs, (∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs σs))) →
      ∀ ws vs, VTys Pf ws ((fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)).map Prod.fst) →
      VTys Pf vs ((ps.map (Param.subst (TSubst.mk αs σs))).map Param.ty) →
      ∃ v, m0 (TSubst.mk αs σs, bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)) ws) v ∧
        VTy Pf v (τ.subst (TSubst.mk αs σs)) ∧
        EBody Pf (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)) ws)
          (B.subst (TSubst.mk αs σs)) v ∧
        ∀ v', EBody Pf (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)) ws)
          (B.subst (TSubst.mk αs σs)) v' → v' = v := by
    intro σs hsem ws vs hws hvs
    have hA : Agree Pf (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs ++
        bindFields (fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)) ws)
        ((ctx ps ++ fieldCtx fs).substC (TSubst.mk αs σs)) := by
      rw [substC_append, ← ctx_subst, ← fieldCtx_subst]; exact agree_call hvs hws
    exact h0 (TSubst.mk αs σs, _) ⟨base_zip H hsem hsh, hA⟩
  refine ⟨(), fun σs _ hsem ws vs hws hvs v hb => ?_, fun σs _ hsem ws vs hws hvs => ?_⟩
  · obtain ⟨w, hw, _, _, hu⟩ := hp σs hsem ws vs hws hvs
    rw [hu v hb]; exact hw
  · obtain ⟨w, _, hwt, hb, hu⟩ := hp σs hsem ws vs hws hvs
    exact ⟨w, hb, hwt, hu⟩

theorem df_dconcept {P : List (Decl S)} (αs : List Name) (C : Name) (Qs : List (Constr S)) :
    DF Pf ⟨.dcl P (.concept αs C Qs), ()⟩ (fun _ _ => True) :=
  fun _ _ => ⟨(), trivial, trivial⟩

theorem df_struct0 {P : List (Decl S)} (h : Option (Header S)) (O : Name) (fs : List (Ty S × Name)) :
    DF Pf ⟨.dcl P (.struct h O fs none), ()⟩ (fun _ _ => True) := by
  intro _ _
  refine ⟨(), trivial, ?_⟩
  cases h <;> trivial

theorem df_pnil : DF Pf ⟨.prog [], ()⟩ (fun _ _ => True) := fun _ _ => ⟨(), trivial, trivial⟩

theorem df_psnoc (P : List (Decl S)) (d : Decl S) (m0 m1 : FEnv S → Unit → Prop)
    (h0 : DF Pf ⟨.prog P, ()⟩ m0) (h1 : DF Pf ⟨.dcl P d, ()⟩ m1) :
    DF Pf ⟨.prog (P ++ [d]), ()⟩ (fun E _ => m0 E () ∧ m1 E ()) := by
  intro E H
  obtain ⟨u, hu, _⟩ := h0 E (hyp_prefix H)
  obtain ⟨u', hu', _⟩ := h1 E (hyp_prefix H)
  cases u; cases u'
  exact ⟨(), ⟨hu, hu'⟩, trivial⟩

/-- **Every form of FJlt's typed signature preserves definedness**, on the
domain `dom`, with a value in the range `rng`. -/
theorem tjlt_defined : ∀ {sa : (tsig S).Srt} (φ : (tsig S).Form sa),
    PreservesSrc (DF Pf) (Sg := tsig S) φ := by
  intro ⟨s, a⟩ ⟨⟨φ, as⟩, h⟩
  cases φ with
  | var x _ => exact fun _ _ => df_var x a h
  | const c => exact fun _ _ => df_const c a h
  | un u => exact fun ms hms => df_un u a (as ⟨0, lt0⟩) ms h (hms ⟨0, lt0⟩)
  | bin o =>
    exact fun ms hms => df_bin o a (as ⟨0, lt0⟩) (as ⟨1, lt1⟩) ms h (hms ⟨0, lt0⟩) (hms ⟨1, lt1⟩)
  | div o =>
    exact fun ms hms => df_div o a (as ⟨0, lt0⟩) (as ⟨1, lt1⟩) ms h (hms ⟨0, lt0⟩) (hms ⟨1, lt1⟩)
  | cond =>
    exact fun ms hms => df_cond a (as ⟨0, lt0⟩) (as ⟨1, lt1⟩) (as ⟨2, lt2⟩) ms h
      (hms ⟨0, lt0⟩) (hms ⟨1, lt1⟩) (hms ⟨2, lt2⟩)
  | cast τ' τ hc => exact fun ms hms => df_cast τ' τ hc a (as ⟨0, lt0⟩) ms h (hms ⟨0, lt0⟩)
  | call f ps B τ i hi =>
    exact fun ms hms => df_call f ps B τ (List.mem_of_getElem? hi) a (as ⟨0, lt0⟩) (ms ⟨0, lt0⟩) h
      (hms ⟨0, lt0⟩)
  | use αs Qs ps B τ f σs i hi hlen =>
    exact fun ms hms => df_use αs Qs ps B τ f σs (List.mem_of_getElem? hi) hlen a (as ⟨1, lt1⟩)
      (ms ⟨0, lt0⟩) (ms ⟨1, lt1⟩) h (hms ⟨0, lt0⟩) (hms ⟨1, lt1⟩)
  | req ps rs r τ j tq hN hj =>
    exact fun ms hms => df_req ps rs r τ j tq hN hj a (as ⟨0, lt0⟩) (ms ⟨0, lt0⟩) h (hms ⟨0, lt0⟩)
  | conv ps rs r τ j tq hN hj =>
    exact fun ms hms => df_conv ps rs r τ j tq hN hj a (as ⟨0, lt0⟩) (ms ⟨0, lt0⟩) h (hms ⟨0, lt0⟩)
  | obj O fs τ ps B i hi =>
    exact fun ms hms => df_obj O fs τ ps B (List.mem_of_getElem? hi) a (as ⟨0, lt0⟩) (as ⟨1, lt1⟩)
      (ms ⟨0, lt0⟩) (ms ⟨1, lt1⟩) h (hms ⟨0, lt0⟩) (hms ⟨1, lt1⟩)
  | objUse O σs αs Qs fs τ ps B i hi hlen =>
    exact fun ms hms => df_objUse O σs αs Qs fs τ ps B (List.mem_of_getElem? hi) hlen a
      (as ⟨0, lt0⟩) (as ⟨2, lt2⟩) (ms ⟨0, lt0⟩) (ms ⟨1, lt1⟩) (ms ⟨2, lt2⟩) h
      (hms ⟨0, lt0⟩) (hms ⟨1, lt1⟩) (hms ⟨2, lt2⟩)
  | agg => exact fun ms hms => df_agg a (as ⟨0, lt0⟩) (ms ⟨0, lt0⟩) h (hms ⟨0, lt0⟩)
  | mem O fs c y τ k hd hτ hk =>
    exact fun ms hms => df_mem O fs c y τ hd hτ a (as ⟨0, lt0⟩) (ms ⟨0, lt0⟩) h (hms ⟨0, lt0⟩)
  | memUse O σs hd fs c y τ k hm hlen hτ hk =>
    exact fun ms hms => df_memUse O σs hd fs c y τ hm hτ a (as ⟨0, lt0⟩) (ms ⟨0, lt0⟩) h
      (hms ⟨0, lt0⟩)
  | anil => exact fun _ _ => df_anil a h
  | acons =>
    exact fun ms hms => df_acons a (as ⟨1, lt1⟩) (as ⟨0, lt0⟩) (ms ⟨0, lt0⟩) (ms ⟨1, lt1⟩) h
      (hms ⟨0, lt0⟩) (hms ⟨1, lt1⟩)
  | named t hN => exact fun _ _ => df_named t hN
  | concept C σs αs Qs hc hlen =>
    exact fun ms hms => df_concept C σs αs Qs hc hlen (ms ⟨0, lt0⟩) (hms ⟨0, lt0⟩)
  | ereq ps rs => exact fun ms hms => df_ereq ps rs (ms ⟨0, lt0⟩) (hms ⟨0, lt0⟩)
  | enil => exact fun _ _ => df_enil
  | econs Q Qs =>
    exact fun ms hms => df_econs Q Qs (ms ⟨0, lt0⟩) (ms ⟨1, lt1⟩) (hms ⟨0, lt0⟩) (hms ⟨1, lt1⟩)
  | rnil => exact fun _ _ => df_rnil
  | rcons r τ rs =>
    exact fun ms hms => df_rcons r τ rs (ms ⟨0, lt0⟩) (ms ⟨1, lt1⟩) (as ⟨0, lt0⟩) h
      (hms ⟨0, lt0⟩) (hms ⟨1, lt1⟩)
  | rconv r τ' τ rs hc =>
    exact fun ms hms => df_rconv r τ' τ rs hc (ms ⟨0, lt0⟩) (ms ⟨1, lt1⟩) (as ⟨0, lt0⟩) h
      (hms ⟨0, lt0⟩) (hms ⟨1, lt1⟩)
  | assign => exact fun ms hms => df_assign a (as ⟨0, lt0⟩) (ms ⟨0, lt0⟩) h (hms ⟨0, lt0⟩)
  | sIte =>
    exact fun ms hms => df_sIte a (as ⟨0, lt0⟩) (as ⟨1, lt1⟩) (as ⟨2, lt2⟩) ms h
      (hms ⟨0, lt0⟩) (hms ⟨1, lt1⟩) (hms ⟨2, lt2⟩)
  | decl σ x =>
    exact fun ms hms => df_decl σ x a (as ⟨0, lt0⟩) (as ⟨1, lt1⟩) (ms ⟨0, lt0⟩) (ms ⟨1, lt1⟩) h
      (hms ⟨0, lt0⟩) (hms ⟨1, lt1⟩)
  | ret => exact fun ms hms => df_ret a (as ⟨0, lt0⟩) (ms ⟨0, lt0⟩) h (hms ⟨0, lt0⟩)
  | branch =>
    exact fun ms hms => df_branch a (as ⟨0, lt0⟩) (as ⟨1, lt1⟩) (as ⟨2, lt2⟩) ms h
      (hms ⟨0, lt0⟩) (hms ⟨1, lt1⟩) (hms ⟨2, lt2⟩)
  | loop i n x hn _ => exact fun ms hms => df_loop i n x hn a (as ⟨0, lt0⟩) (ms ⟨0, lt0⟩) h (hms ⟨0, lt0⟩)
  | fn τ f ps B => exact fun ms hms => df_fn τ f ps B (ms ⟨0, lt0⟩) (as ⟨0, lt0⟩) h (hms ⟨0, lt0⟩)
  | tmpl αs Qs τ f ps B =>
    exact fun ms hms => df_tmpl αs Qs τ f ps B h.2 (ms ⟨0, lt0⟩) (as ⟨0, lt0⟩) h.1 (hms ⟨0, lt0⟩)
  | strct O fs τ ps B =>
    exact fun ms hms => df_strct O fs τ ps B (ms ⟨0, lt0⟩) (as ⟨0, lt0⟩) h (hms ⟨0, lt0⟩)
  | strctT αs Qs O fs τ ps B =>
    exact fun ms hms => df_strctT αs Qs O fs τ ps B h.2 (ms ⟨0, lt0⟩) (as ⟨0, lt0⟩) h.1
      (hms ⟨0, lt0⟩)
  | dconcept αs C Qs => exact fun _ _ => df_dconcept αs C Qs
  | struct0 h' O fs => exact fun _ _ => df_struct0 h' O fs
  | pnil => exact fun _ _ => df_pnil
  | psnoc P d =>
    exact fun ms hms => df_psnoc P d (ms ⟨0, lt0⟩) (ms ⟨1, lt1⟩) (hms ⟨0, lt0⟩) (hms ⟨1, lt1⟩)


/-! ## Every term has a value, and exactly one -/

/-- **Every term of FJlt's typed signature is defined** on the domain `dom`,
with a value in `rng`, by Theorem `defined_all`. -/
theorem tjlt_defined_all {sa : (tsig S).Srt} (t : Term (tsig S) sa) :
    DF Pf sa ((tsrc Pf).eval t) :=
  defined_all (Src := tsrc Pf) (dom Pf) (rng Pf) tjlt_defined t

/-- The domain of definedness is in that of single-valuedness. -/
theorem dom_sv {sa : (tsig S).Srt} {E : FEnv S} (h : dom Pf sa E) : svDom Pf sa.1 E := by
  obtain ⟨s, a⟩ := sa
  cases s with
  | expr => exact ⟨h.1.hyp, h.1.sem⟩
  | args => exact ⟨h.1.hyp, h.1.sem⟩
  | ent => exact ⟨h.hyp, h.sem⟩
  | ents => exact ⟨h.hyp, h.sem⟩
  | reqs => exact ⟨h.hyp, h.sem⟩
  | step => exact ⟨h.1.hyp, h.1.sem⟩
  | body => exact ⟨h.1.hyp, h.1.sem⟩
  | dcl => exact ⟨h, fun _ _ h => nomatch h⟩
  | prog => exact ⟨h, fun _ _ h => nomatch h⟩

/-- **Every term of FJlt's typed signature is total** on `dom`: a value by
Theorem `defined_all`, at most one by Theorem `singleValued_all` at the term
of `fsig` it erases to (`fjlt_sv_all`), joined by `total_iff`. -/
theorem tjlt_total_all {sa : (tsig S).Srt} (t : Term (tsig S) sa) :
    Total (Src := tsrc Pf) (dom Pf) sa ((tsrc Pf).eval t) := by
  refine (total_iff (Src := tsrc Pf) (dom Pf) sa _).2 ⟨fun E hE => ?_, fun E hE v v' hv hv' => ?_⟩
  · obtain ⟨v, hv, _⟩ := tjlt_defined_all t E hE
    exact ⟨v, hv, trivial⟩
  · rw [show (tsrc Pf).eval t = (fsrc Pf).eval (Term.erase Ann Ok t) from
      eval_erase Ann Ok (fsrc Pf) t] at hv hv'
    exact fjlt_sv_all (Pf := Pf) (s := sa.1) (Term.erase (Sg := fsig S) Ann Ok t) E (dom_sv hE) v v' hv hv'

/-- What the domain asks of an environment beyond the declarations: the
constraints of the records in scope hold by their meaning at its types and
are shaped; the variables agree with the context; the divisors of the guards
are safe. -/
def EnvOK (Pf : List (Decl S)) : (tsig S).Srt → FEnv S → Prop
  | ⟨.expr _ DR Γ, a⟩, E => (∀ Q b, (Q, b) ∈ DR → Sem Pf (Q.subst E.1) ∧ Q.Shaped) ∧
      Agree Pf E.2 (Γ.substC E.1) ∧ GOK3 Pf E.1 E.2 a.2.2
  | ⟨.args _ DR Γ, a⟩, E => (∀ Q b, (Q, b) ∈ DR → Sem Pf (Q.subst E.1) ∧ Q.Shaped) ∧
      Agree Pf E.2 (Γ.substC E.1) ∧ GOK3 Pf E.1 E.2 a.2.2
  | ⟨.ent _ DR _, _⟩, E => ∀ Q b, (Q, b) ∈ DR → Sem Pf (Q.subst E.1) ∧ Q.Shaped
  | ⟨.ents _ DR _, _⟩, E => ∀ Q b, (Q, b) ∈ DR → Sem Pf (Q.subst E.1) ∧ Q.Shaped
  | ⟨.reqs _ DR _ _, _⟩, E => ∀ Q b, (Q, b) ∈ DR → Sem Pf (Q.subst E.1) ∧ Q.Shaped
  | ⟨.step _ DR Γ, _⟩, E => (∀ Q b, (Q, b) ∈ DR → Sem Pf (Q.subst E.1) ∧ Q.Shaped) ∧
      Agree Pf E.2 (Γ.substC E.1)
  | ⟨.body _ DR Γ, _⟩, E => (∀ Q b, (Q, b) ∈ DR → Sem Pf (Q.subst E.1) ∧ Q.Shaped) ∧
      Agree Pf E.2 (Γ.substC E.1)
  | ⟨.dcl _ _, _⟩, _ => True
  | ⟨.prog _, _⟩, _ => True

theorem dom_of {sa : (tsig S).Srt} {E : FEnv S} (H : Hyp Pf sa.1.decls) (h : EnvOK Pf sa E) :
    dom Pf sa E := by
  obtain ⟨s, a⟩ := sa
  cases s with
  | expr => exact ⟨⟨H, fun Q b hm => (h.1 Q b hm).1, fun Q b hm => (h.1 Q b hm).2⟩, h.2⟩
  | args => exact ⟨⟨H, fun Q b hm => (h.1 Q b hm).1, fun Q b hm => (h.1 Q b hm).2⟩, h.2⟩
  | ent => exact ⟨H, fun Q b hm => (h Q b hm).1, fun Q b hm => (h Q b hm).2⟩
  | ents => exact ⟨H, fun Q b hm => (h Q b hm).1, fun Q b hm => (h Q b hm).2⟩
  | reqs => exact ⟨H, fun Q b hm => (h Q b hm).1, fun Q b hm => (h Q b hm).2⟩
  | step => exact ⟨⟨H, fun Q b hm => (h.1 Q b hm).1, fun Q b hm => (h.1 Q b hm).2⟩, h.2⟩
  | body => exact ⟨⟨H, fun Q b hm => (h.1 Q b hm).1, fun Q b hm => (h.1 Q b hm).2⟩, h.2⟩
  | dcl => exact H
  | prog => exact H

/-! ## Coverage: every typed phrase is a term of `tsig`

The analogue of `cover_e` and its companions, by induction over the typing
judgment: a typed expression, argument list, record, step, body and
declaration is the root of a term of `tsig` annotated with it.  A record
named by the constraints `Δ` needs a record variable for it in `DR`
(`names_ntr`). -/

/-- A term of `tsig` from a form, the annotations of its parts, its side
condition and terms for the parts. -/
theorem cov {s : FSort S} {a : Ann s} (φ : FForm s) (as : (j : Fin φ.arity) → Ann (φ.part j))
    (h : Ok φ a as) (ts : ∀ j, Nonempty (Term (tsig S) ⟨φ.part j, as j⟩)) :
    Nonempty (Term (tsig S) ⟨s, a⟩) :=
  ⟨.node (Sg := tsig S) ⟨⟨φ, as⟩, h⟩ (fun j => Classical.choice (ts j))⟩

/-- Two things of a family over `Fin 2`. -/
def dpair {A : Fin 2 → Type} (x : A ⟨0, lt0⟩) (y : A ⟨1, lt1⟩) : (j : Fin 2) → A j
  | ⟨0, _⟩ => x
  | ⟨1, _⟩ => y

/-- Three things of a family over `Fin 3`. -/
def dtriple {A : Fin 3 → Type} (x : A ⟨0, lt0⟩) (y : A ⟨1, lt1⟩) (z : A ⟨2, lt2⟩) : (j : Fin 3) → A j
  | ⟨0, _⟩ => x
  | ⟨1, _⟩ => y
  | ⟨2, _⟩ => z

theorem fin1_dall {p : Fin 1 → Prop} (h0 : p ⟨0, lt0⟩) : ∀ j, p j
  | ⟨0, _⟩ => h0

theorem fin2_dall {p : Fin 2 → Prop} (h0 : p ⟨0, lt0⟩) (h1 : p ⟨1, lt1⟩) : ∀ j, p j
  | ⟨0, _⟩ => h0
  | ⟨1, _⟩ => h1

theorem fin3_dall {p : Fin 3 → Prop} (h0 : p ⟨0, lt0⟩) (h1 : p ⟨1, lt1⟩) (h2 : p ⟨2, lt2⟩) :
    ∀ j, p j
  | ⟨0, _⟩ => h0
  | ⟨1, _⟩ => h1
  | ⟨2, _⟩ => h2

/-- What the constraints `Δ` name has a record term in `DR`, where each
constraint of `Δ` has a record variable. -/
theorem names_ntr {P : List (Decl S)} {Δ : List (Constr S)} {DR : List (Constr S × TVar)}
    (hDR : ∀ Q ∈ Δ, ∃ a, (Q, a) ∈ DR) : ∀ {Q : Constr S}, Names P Δ Q → ∃ t, NTr P DR Q t
  | _, .here hm => let ⟨_, ha⟩ := hDR _ hm; ⟨_, .here ha⟩
  | _, .unfold hN hc hq rfl => by
    obtain ⟨t, ht⟩ := names_ntr hDR hN
    obtain ⟨k, hk⟩ := List.mem_iff_getElem?.1 hq
    exact ⟨_, .unfold ht hc hk rfl⟩

theorem fieldIdx_of_fieldTy {y : Name} {τ : Ty S} :
    ∀ {fs : List (Ty S × Name)}, fieldTy fs y = some τ → ∃ k, fieldIdx fs y = some k
  | [], h => nomatch h
  | f :: fs, h => by
    by_cases e : f.2 = y
    · exact ⟨0, by simp [fieldIdx, e]⟩
    · simp only [fieldTy, e, ite_false] at h
      obtain ⟨k, hk⟩ := fieldIdx_of_fieldTy h
      exact ⟨k + 1, by simp [fieldIdx, e, hk]⟩

section Cover
variable {P : List (Decl S)} {Δ : List (Constr S)} {DR : List (Constr S × TVar)}

mutual
theorem cov_e (hW : WF P) (hΔs : ∀ Q ∈ Δ, Q.Shaped) (hDR : ∀ Q ∈ Δ, ∃ a, (Q, a) ∈ DR)
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} (h : Typed P Δ Γ e τ) :
    ∀ {G : List (Expr S)}, e.Guarded G → Nonempty (Term (tsig S) ⟨.expr P DR Γ, (e, τ, G)⟩) :=
  match h with
  | .T_Var hl => fun _ => cov (.var _ hl) (fun j => j.elim0) ⟨rfl, hl⟩ (fun j => j.elim0)
  | @Typed.T_Const _ _ _ _ c _ hc => fun _ => by
    subst hc
    exact cov (.const (P := P) (DR := DR) (Γ := Γ) c) (fun j => j.elim0) (.inl ⟨rfl, rfl⟩)
      (fun j => j.elim0)
  | @Typed.T_Cid _ _ _ _ C σs b _ _ _ _ => fun _ =>
    cov (.const (S.ofBool b)) (fun j => j.elim0) (.inr ⟨C, σs, b, rfl, rfl, rfl⟩) (fun j => j.elim0)
  | @Typed.T_Un _ _ _ _ u e₀ b₁ b hu he => fun hg => by
    simp only [Expr.Guarded] at hg
    exact cov (.un u) (fun _ => (e₀, .atom b₁, _)) ⟨rfl, rfl, b₁, b, hu, rfl, rfl⟩
      (fin1_dall (cov_e hW hΔs hDR he hg))
  | @Typed.T_Op _ _ _ _ o e₁ e₂ b₁ b₂ b hb h₁ h₂ => fun hg => by
    simp only [Expr.Guarded] at hg
    exact cov (.bin o) (two (e₁, .atom b₁, _) (e₂, .atom b₂, _))
      ⟨rfl, rfl, rfl, b₁, b₂, b, hb, rfl, rfl, rfl⟩
      (fin2_dall (cov_e hW hΔs hDR h₁ hg.1) (cov_e hW hΔs hDR h₂ hg.2))
  | @Typed.T_Div _ _ _ _ o e₁ e₂ b₁ b₂ b hb h₁ h₂ => fun hg => by
    simp only [Expr.Guarded] at hg
    exact cov (.div o) (two (e₁, .atom b₁, _) (e₂, .atom b₂, _))
      ⟨rfl, rfl, rfl, hg.2.2, b₁, b₂, b, hb, rfl, rfl, rfl⟩
      (fin2_dall (cov_e hW hΔs hDR h₁ hg.1) (cov_e hW hΔs hDR h₂ hg.2.1))
  | @Typed.T_Choice _ _ _ _ e₀ e₁ e₂ τ h₀ h₁ h₂ => fun hg => by
    simp only [Expr.Guarded] at hg
    exact cov .cond (three (e₀, .atom S.bool, _) (e₁, τ, (guards e₀).1 ++ _)
        (e₂, τ, (guards e₀).2 ++ _))
      ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩
      (fin3_dall (cov_e hW hΔs hDR h₀ hg.1) (cov_e hW hΔs hDR h₁ hg.2.1)
        (cov_e hW hΔs hDR h₂ hg.2.2))
  | @Typed.T_Cast _ _ _ _ e₀ τ τ' he hc => fun hg => by
    simp only [Expr.Guarded] at hg
    exact cov (.cast τ' τ hc) (fun _ => (e₀, τ', _)) ⟨rfl, rfl, rfl, rfl⟩
      (fin1_dall (cov_e hW hΔs hDR he hg))
  | @Typed.T_Call _ _ _ _ f ts es τ ps B hm hts ha => fun hg => by
    simp only [Expr.Guarded] at hg
    have t0 := cov_args hW hΔs hDR ha hg
    subst hts
    obtain ⟨i, hi⟩ := List.mem_iff_getElem?.1 hm
    exact cov (.call f ps B τ i hi) (fun _ => (es, ps.map Param.ty, _)) ⟨rfl, rfl, rfl, rfl⟩
      (fin1_dall t0)
  | @Typed.T_Use _ _ _ _ f ts es τ' τ αs Qs ps B σs hm hlen hQ hts ha hτ => fun hg => by
    simp only [Expr.Guarded] at hg
    obtain ⟨_, hQw, _, _⟩ := wf_template hW hm
    have t0 := cov_entall hW hΔs hDR hQ (shaped_map _ hQw)
    have t1 := cov_args hW hΔs hDR ha hg
    subst hts hτ
    obtain ⟨i, hi⟩ := List.mem_iff_getElem?.1 hm
    exact cov (.use αs Qs ps B τ f σs i hi hlen)
      (dpair () (es, ps.map (fun p : Param S => p.ty.subst (TSubst.mk αs σs)), _))
      ⟨rfl, rfl, rfl, rfl⟩ (fin2_dall t0 t1)
  | @Typed.T_Req _ _ _ _ _ ps rs r τ es hN hr ha he => fun hg => by
    subst he
    obtain ⟨tq, hNt⟩ := names_ntr hDR hN
    obtain ⟨j, hj⟩ := List.mem_iff_getElem?.1 hr
    obtain ⟨hnd, hsh⟩ := names_shaped (fun _ h => h) hW hΔs hN
    have hlen : es.length = ps.length := by simpa using ha.length
    have hgl := req_guard (hsh _ hr) hnd hlen hg
    exact cov (.req ps rs r τ j tq hNt hj) (fun _ => (es, ps.map Param.ty, _)) ⟨rfl, rfl, rfl, rfl⟩
      (fin1_dall (cov_args hW hΔs hDR ha hgl))
  | @Typed.T_Conv _ _ _ _ _ ps rs r τ es hN hr ha he => fun hg => by
    subst he
    simp only [Expr.Guarded] at hg
    obtain ⟨tq, hNt⟩ := names_ntr hDR hN
    obtain ⟨j, hj⟩ := List.mem_iff_getElem?.1 hr
    obtain ⟨hnd, hsh⟩ := names_shaped (fun _ h => h) hW hΔs hN
    have hlen : es.length = ps.length := by simpa using ha.length
    have hgl := req_guard (hsh _ hr) hnd hlen hg
    exact cov (.conv ps rs r τ j tq hNt hj) (fun _ => (es, ps.map Param.ty, _)) ⟨rfl, rfl, rfl, rfl⟩
      (fin1_dall (cov_args hW hΔs hDR ha hgl))
  | @Typed.T_Obj _ _ _ _ O e₀ es fs τ ps B he hm ha => fun hg => by
    simp only [Expr.Guarded] at hg
    obtain ⟨i, hi⟩ := List.mem_iff_getElem?.1 hm
    exact cov (.obj O fs τ ps B i hi) (dpair (e₀, .str O, _) (es, ps.map Param.ty, _))
      ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩
      (fin2_dall (cov_e hW hΔs hDR he hg.1) (cov_args hW hΔs hDR ha hg.2))
  | @Typed.T_ObjUse _ _ _ _ O σs e₀ es αs Qs fs τ τ' ps B he hm hlen hQ ha hτ => fun hg => by
    simp only [Expr.Guarded] at hg
    subst hτ
    obtain ⟨i, hi⟩ := List.mem_iff_getElem?.1 hm
    obtain ⟨_, hQw, _, _⟩ := wf_struct_t hW hm
    exact cov (.objUse O σs αs Qs fs τ ps B i hi hlen)
      (dtriple (e₀, .app O σs, _) () (es, ps.map (fun p : Param S => p.ty.subst (TSubst.mk αs σs)), _))
      ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩
      (fin3_dall (cov_e hW hΔs hDR he hg.1) (cov_entall hW hΔs hDR hQ (shaped_map _ hQw))
        (cov_args hW hΔs hDR ha hg.2))
  | @Typed.T_Agg _ _ _ _ O es fs c hm ha => fun hg => by
    simp only [Expr.Guarded] at hg
    exact cov .agg (fun _ => (es, fs.map Prod.fst, _)) ⟨rfl, .inl ⟨O, fs, c, hm, rfl, rfl, rfl⟩⟩
      (fin1_dall (cov_args hW hΔs hDR ha hg))
  | @Typed.T_AggUse _ _ _ _ O σs es αs Qs fs c hm hlen _ _ ha => fun hg => by
    simp only [Expr.Guarded] at hg
    exact cov .agg (fun _ => (es, fs.map (fun f : Ty S × Name => f.1.subst (TSubst.mk αs σs)), _))
      ⟨rfl, .inr ⟨O, σs, αs, Qs, fs, c, hm, hlen, rfl, rfl, rfl⟩⟩
      (fin1_dall (cov_args hW hΔs hDR ha hg))
  | @Typed.T_Mem _ _ _ _ O e₀ y fs c τ he hm hf => fun hg => by
    simp only [Expr.Guarded] at hg
    obtain ⟨k, hk⟩ := fieldIdx_of_fieldTy hf
    exact cov (.mem O fs c y τ k hm hf hk) (fun _ => (e₀, .str O, _)) ⟨rfl, rfl, rfl, rfl⟩
      (fin1_dall (cov_e hW hΔs hDR he hg))
  | @Typed.T_MemUse _ _ _ _ O σs e₀ y hd fs c τ τ' he hm hlen hf hτ => fun hg => by
    simp only [Expr.Guarded] at hg
    subst hτ
    obtain ⟨k, hk⟩ := fieldIdx_of_fieldTy hf
    exact cov (.memUse O σs hd fs c y τ k hm hlen hf hk) (fun _ => (e₀, .app O σs, _))
      ⟨rfl, rfl, rfl, rfl⟩ (fin1_dall (cov_e hW hΔs hDR he hg))
termination_by structural h

theorem cov_args (hW : WF P) (hΔs : ∀ Q ∈ Δ, Q.Shaped) (hDR : ∀ Q ∈ Δ, ∃ a, (Q, a) ∈ DR)
    {Γ : Ctx S} {es : List (Expr S)} {τs : List (Ty S)} (h : TArgs P Δ Γ es τs) :
    ∀ {G : List (Expr S)}, Expr.GuardedL G es →
      Nonempty (Term (tsig S) ⟨.args P DR Γ, (es, τs, G)⟩) :=
  match h with
  | .nil => fun _ => cov .anil (fun j => j.elim0) ⟨rfl, rfl⟩ (fun j => j.elim0)
  | @TArgs.cons _ _ _ _ e es τ τs he hs => fun hg => by
    simp only [Expr.GuardedL] at hg
    exact cov .acons (dpair (e, τ, _) (es, τs, _)) ⟨rfl, rfl, rfl, rfl⟩
      (fin2_dall (cov_e hW hΔs hDR he hg.1) (cov_args hW hΔs hDR hs hg.2))
termination_by structural h

theorem cov_ent (hW : WF P) (hΔs : ∀ Q ∈ Δ, Q.Shaped) (hDR : ∀ Q ∈ Δ, ∃ a, (Q, a) ∈ DR)
    {Q : Constr S} (h : Ent P Δ Q) : Q.Shaped → Nonempty (Term (tsig S) ⟨.ent P DR Q, ()⟩) :=
  match h with
  | .Q_Named hN => fun _ => by
    obtain ⟨t, hNt⟩ := names_ntr hDR hN
    exact cov (.named t hNt) (fun j => j.elim0) trivial (fun j => j.elim0)
  | @Ent.Q_Concept _ _ _ C σs αs Qs hc hlen hall => fun _ => by
    obtain ⟨_, hQw⟩ := wf_concept hW hc
    exact cov (.concept C σs αs Qs hc hlen) (fun _ => ()) trivial
      (fin1_dall (cov_entall hW hΔs hDR hall (shaped_map _ hQw)))
  | @Ent.Q_Req _ _ _ ps rs hrs => fun hsh => by
    obtain ⟨_, hshape⟩ := hsh
    exact cov (.ereq ps rs) (fun _ => ()) trivial
      (fin1_dall (cov_reqs hW hΔs hDR hrs ps rfl (fun r hr => (hshape r hr).guarded)))
termination_by structural h

theorem cov_entall (hW : WF P) (hΔs : ∀ Q ∈ Δ, Q.Shaped) (hDR : ∀ Q ∈ Δ, ∃ a, (Q, a) ∈ DR)
    {Qs : List (Constr S)} (h : EntAll P Δ Qs) :
    (∀ Q ∈ Qs, Q.Shaped) → Nonempty (Term (tsig S) ⟨.ents P DR Qs, ()⟩) :=
  match h with
  | .nil => fun _ => cov .enil (fun j => j.elim0) trivial (fun j => j.elim0)
  | @EntAll.cons _ _ _ Q Qs he hs => fun hsh =>
    cov (.econs Q Qs) (dpair () ()) trivial
      (fin2_dall (cov_ent hW hΔs hDR he (hsh _ (List.mem_cons_self ..)))
        (cov_entall hW hΔs hDR hs (fun Q h => hsh Q (List.mem_cons_of_mem _ h))))
termination_by structural h

theorem cov_reqs (hW : WF P) (hΔs : ∀ Q ∈ Δ, Q.Shaped) (hDR : ∀ Q ∈ Δ, ∃ a, (Q, a) ∈ DR)
    {Γ : Ctx S} {rs : List (Req S)} (h : ReqsOK P Δ Γ rs) :
    ∀ ps, Γ = ctx ps → (∀ r ∈ rs, r.expr.Guarded []) →
      Nonempty (Term (tsig S) ⟨.reqs P DR ps rs, ()⟩) :=
  match h with
  | .nil => fun _ _ _ => cov .rnil (fun j => j.elim0) trivial (fun j => j.elim0)
  | @ReqsOK.cons _ _ _ _ r τ rs ht hs => fun ps hΓ hg => by
    have t0 := cov_e hW hΔs hDR ht (hg _ (List.mem_cons_self ..))
    have t1 := cov_reqs hW hΔs hDR hs ps hΓ (fun r h => hg r (List.mem_cons_of_mem _ h))
    rw [hΓ] at t0
    exact cov (.rcons r τ rs) (dpair (r, τ, []) ()) rfl (fin2_dall t0 t1)
  | @ReqsOK.conv _ _ _ _ r τ τ' rs ht hc hs => fun ps hΓ hg => by
    have t0 := cov_e hW hΔs hDR ht (hg _ (List.mem_cons_self ..))
    have t1 := cov_reqs hW hΔs hDR hs ps hΓ (fun r h => hg r (List.mem_cons_of_mem _ h))
    rw [hΓ] at t0
    exact cov (.rconv r τ' τ rs hc) (dpair (r, τ', []) ()) rfl (fin2_dall t0 t1)
termination_by structural h
end


theorem cov_step (hW : WF P) (hΔs : ∀ Q ∈ Δ, Q.Shaped) (hDR : ∀ Q ∈ Δ, ∃ a, (Q, a) ∈ DR)
    {Γ : Ctx S} {x : Name} {st : Step S} {τ : Ty S} (h : TStep P Δ Γ x st τ) (hg : st.Guarded) :
    Nonempty (Term (tsig S) ⟨.step P DR Γ, (x, st, τ)⟩) :=
  match h with
  | @TStep.T_Assign _ _ _ _ _ e _ he => by
    simp only [Step.Guarded] at hg
    exact cov .assign (fun _ => (e, τ, [])) ⟨rfl, rfl, rfl⟩ (fin1_dall (cov_e hW hΔs hDR he hg))
  | @TStep.T_StepIf _ _ _ _ _ e₀ e₁ e₂ _ h₀ h₁ h₂ => by
    simp only [Step.Guarded] at hg
    exact cov .sIte (three (e₀, .atom S.bool, []) (e₁, τ, (guards e₀).1) (e₂, τ, (guards e₀).2))
      ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩
      (fin3_dall (cov_e hW hΔs hDR h₀ hg.1) (cov_e hW hΔs hDR h₁ hg.2.1)
        (cov_e hW hΔs hDR h₂ hg.2.2))

theorem cov_body (hW : WF P) (hΔs : ∀ Q ∈ Δ, Q.Shaped) (hDR : ∀ Q ∈ Δ, ∃ a, (Q, a) ∈ DR)
    {Γ : Ctx S} {B : Body S} {τ : Ty S} (h : TBody P Δ Γ B τ) :
    ∀ {ro : List Name}, B.Cond ro → Nonempty (Term (tsig S) ⟨.body P DR Γ, (B, τ)⟩) := by
  induction h with
  | @T_Decl Γ σ x e B τ he _ ih =>
    intro ro hc
    simp only [Body.Cond] at hc
    exact cov (.decl σ x) (dpair (e, σ, []) (B, τ)) ⟨rfl, rfl, rfl, rfl⟩
      (fin2_dall (cov_e hW hΔs hDR he hc.1) (ih hc.2))
  | @T_Return Γ e τ he =>
    intro ro hc
    simp only [Body.Cond] at hc
    exact cov .ret (fun _ => (e, τ, [])) ⟨rfl, rfl, rfl⟩ (fin1_dall (cov_e hW hΔs hDR he hc))
  | @T_Branch Γ e₀ e₁ e₂ τ h₀ h₁ h₂ =>
    intro ro hc
    simp only [Body.Cond] at hc
    exact cov .branch (three (e₀, .atom S.bool, []) (e₁, τ, (guards e₀).1) (e₂, τ, (guards e₀).2))
      ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩
      (fin3_dall (cov_e hW hΔs hDR h₀ hc.1) (cov_e hW hΔs hDR h₁ hc.2.1)
        (cov_e hW hΔs hDR h₂ hc.2.2))
  | @T_Loop Γ i n x st τ hn hx hs =>
    intro ro hc
    simp only [Body.Cond] at hc
    exact cov (.loop i n x hn hx) (fun _ => (x, st, τ)) ⟨rfl, rfl, rfl, hx⟩
      (fin1_dall (cov_step hW hΔs hDR hs hc.2.2.2.2))

end Cover

theorem zip_qvars : ∀ (Qs : List (Constr S)) (k : Nat), ∀ Q ∈ Qs, ∃ a, (Q, a) ∈ Qs.zip (qvars k Qs)
  | [], _, _, h => nomatch h
  | Q' :: Qs, k, Q, h => by
    rcases List.mem_cons.1 h with rfl | h
    · exact ⟨.req k, by simp [qvars]⟩
    · obtain ⟨a, ha⟩ := zip_qvars Qs (k + 1) Q h
      exact ⟨a, by simp only [qvars, List.zip_cons_cons]; exact List.mem_cons_of_mem _ ha⟩

/-- **Coverage of a declaration**: a declaration that is ok and meets the
conditions is the root of a term of `tsig`. -/
theorem cov_dcl {P : List (Decl S)} (hW : WF P) {d : Decl S} (hd : DeclOK P d) (hc : d.Cond) :
    Nonempty (Term (tsig S) ⟨.dcl P d, ()⟩) := by
  have h0 : ∀ Q ∈ ([] : List (Constr S)), Q.Shaped := fun _ h => nomatch h
  have h1 : ∀ Q ∈ ([] : List (Constr S)), ∃ a, (Q, a) ∈ ([] : List (Constr S × TVar)) :=
    fun _ h => nomatch h
  cases hd with
  | @D_Concept αs C Qs _ _ => exact cov (.dconcept αs C Qs) (fun j => j.elim0) trivial (fun j => j.elim0)
  | @D_Fun τ f ps B _ _ hB =>
    exact cov (.fn τ f ps B) (fun _ => (B, τ)) rfl (fin1_dall (cov_body hW h0 h1 hB hc))
  | @D_Template αs Qs τ f ps B _ hQ _ _ hB =>
    exact cov (.tmpl αs Qs τ f ps B) (fun _ => (B, τ)) ⟨rfl, fun Q h => (hQ Q h).shaped⟩
      (fin1_dall (cov_body hW (fun Q h => (hQ Q h).shaped) (zip_qvars Qs 0) hB hc))
  | @D_Struct O fs c _ hcall =>
    cases hcall with
    | none => exact cov (.struct0 none O fs) (fun j => j.elim0) trivial (fun j => j.elim0)
    | @some τ ps B _ _ hB =>
      exact cov (.strct O fs τ ps B) (fun _ => (B, τ)) rfl (fin1_dall (cov_body hW h0 h1 hB hc))
  | @D_StructTemplate αs Qs O fs c _ hQ _ hcall =>
    cases hcall with
    | none => exact cov (.struct0 (some ⟨αs, Qs⟩) O fs) (fun j => j.elim0) trivial (fun j => j.elim0)
    | @some τ ps B _ _ hB =>
      exact cov (.strctT αs Qs O fs τ ps B) (fun _ => (B, τ)) ⟨rfl, fun Q h => (hQ Q h).shaped⟩
        (fin1_dall (cov_body hW (fun Q h => (hQ Q h).shaped) (zip_qvars Qs 0) hB hc))

/-- **A declaration is total, through Theorem `defined_all`**: one that is ok
and meets the conditions, among total declarations (`Hyp`), is total; the
statement of `decl_total3`, by coverage and closure. -/
theorem decl_total_closure {Pf P : List (Decl S)} (H : Hyp Pf P) {d : Decl S} (hd : DeclOK P d)
    (hc : d.Cond) : TotalT Pf d := by
  obtain ⟨t⟩ := cov_dcl (fun e he => H.wf e (H.sub e he)) hd hc
  obtain ⟨_, _, hT⟩ := tjlt_defined_all (Pf := Pf) t ([], []) H
  exact hT

/-! ## The totality of the declarations, through Theorem `closure`

At a program, the property says that its declarations are total, where they
are the program's and the conditions of admission on the program hold; at a
declaration, `DF` says that it is total where those before it are (`dom` is
`Hyp`, `rng` is `TotalT`).  The form that appends a declaration preserves the
first from the two, so Theorem `closure` at a term of the program's sort
gives the totality that `Hyp` asks, and only uniqueness, coherence and
well-formedness are taken from admission. -/

/-- The declarations `P` are total, where they are among `Pf` and `Pf` meets
the conditions of admission that `Hyp` asks besides totality. -/
def ProgTotal (Pf P : List (Decl S)) : Prop :=
  (∀ d, d ∈ P → d ∈ Pf) → Unique3 Pf → Coherent Pf → WF Pf → ∀ d ∈ P, TotalT Pf d

/-- `ProgTotal` at a program, nothing elsewhere. -/
def PT (Pf : List (Decl S)) : (tsig S).Srt → Prop
  | ⟨.prog P, _⟩ => ProgTotal Pf P
  | _ => True

/-- Defined, and at a program its declarations total. -/
abbrev DT (Pf : List (Decl S)) (sa : (tsig S).Srt) (m : FEnv S → (tsrc Pf).Val sa → Prop) : Prop :=
  DF Pf sa m ∧ PT Pf sa

/-- **Every form of `tsig` preserves `DT`**: `DF` by `tjlt_defined`; `PT` at
the empty program trivially, and at `psnoc P d` from `PT` at `P` and the
totality of `d` that `DF` gives at `dcl P d` among the total `P`. -/
theorem tjlt_defined_total : ∀ {sa : (tsig S).Srt} (φ : (tsig S).Form sa),
    PreservesSrc (Src := tsrc Pf) (DT Pf) φ := by
  intro ⟨s, a⟩ φ ms hms
  refine ⟨tjlt_defined φ ms (fun j => (hms j).1), ?_⟩
  obtain ⟨⟨φ, as⟩, h⟩ := φ
  cases φ with
  | pnil => intro _ _ _ _ d hd; exact nomatch hd
  | psnoc P d =>
    intro hs hU hC hW e he
    have h0 : ProgTotal Pf P := (hms ⟨0, lt0⟩).2
    have h1 : DF Pf ⟨.dcl P d, as ⟨1, lt1⟩⟩ (ms ⟨1, lt1⟩) := (hms ⟨1, lt1⟩).1
    have hsP : ∀ x, x ∈ P → x ∈ Pf := fun x hx => hs x (List.mem_append_left _ hx)
    have hT : ∀ x ∈ P, TotalT Pf x := h0 hsP hU hC hW
    rcases List.mem_append.1 he with he | he
    · exact hT e he
    · rw [List.mem_singleton] at he
      subst he
      obtain ⟨_, _, hd⟩ := h1 ([], []) ⟨hsP, hU, hC, hW, hT⟩
      exact hd
  | _ => trivial

/-- **Coverage of a program**: declarations each ok in those before them and
meeting the conditions extend a term of a program's sort. -/
theorem cov_prog : ∀ (ds pre : List (Decl S)), WF (pre ++ ds) → DeclsOK pre ds →
    (∀ d ∈ ds, d.Cond) → Nonempty (Term (tsig S) ⟨.prog pre, ()⟩) →
    Nonempty (Term (tsig S) ⟨.prog (pre ++ ds), ()⟩)
  | [], pre, _, _, _, t => by rw [List.append_nil]; exact t
  | d :: ds, pre, hW, hok, hc, t => by
    have hWp : WF pre := fun e he => hW e (List.mem_append_left _ he)
    have td := cov_dcl hWp hok.1 (hc d (List.mem_cons_self ..))
    have t' : Nonempty (Term (tsig S) ⟨.prog (pre ++ [d]), ()⟩) :=
      cov (.psnoc pre d) (dpair () ()) trivial (fin2_dall t td)
    have e : pre ++ d :: ds = pre ++ [d] ++ ds := by simp
    rw [e]
    exact cov_prog ds (pre ++ [d]) (by rw [← e]; exact hW) hok.2
      (fun x hx => hc x (List.mem_cons_of_mem _ hx)) t'

/-- **Declarations each ok in those before them are total, through Theorem
`closure`** (`closure_src` at `DT`, over the term of their sort that
`cov_prog` gives), where they are unique, coherent and meet the conditions. -/
theorem decls_hyp_closure (P : List (Decl S)) (hU : Unique3 P) (hC : Coherent P)
    (hok : DeclsOK [] P) (hc : ∀ d ∈ P, d.Cond) : Hyp P P := by
  have hW : WF P := wf_decls _ [] hok
  have ht := cov_prog P [] (by rw [List.nil_append]; exact hW) hok hc
    (cov (.pnil (S := S)) (fun j => j.elim0) trivial (fun j => j.elim0))
  rw [List.nil_append] at ht
  obtain ⟨t⟩ := ht
  have h : ProgTotal P P := (closure_src (Src := tsrc P) (DT P) tjlt_defined_total t).2
  exact ⟨fun _ h => h, hU, hC, hW, h (fun _ h => h) hU hC hW⟩

/-- **The declarations of an admitted program are total, through Theorem
`closure`** (`decls_hyp_closure`): the statement of `program_hyp`, whose
totality is not taken from `decls_total3`.  Uniqueness, coherence and
well-formedness are conditions of admission. -/
theorem program_hyp_closure (p : Program S) {R : Ranking p.decls} (had : p.admitted R) :
    Hyp p.decls p.decls :=
  decls_hyp_closure p.decls had.unique had.coherent (items_decls p.items [] had.ok) had.cond

/-- **Totality from admission, form by form.**  In an admitted program, a
term of the typed signature at a sort whose declarations are among the
program's has exactly one value at an environment that `EnvOK` admits: its
erasure, a term of `fsig`, evaluates there to one value, which is moreover
of the annotated type and the value of the rules of the annotated expression
(`rng`).  The totality of the declarations that `dom` asks (`Hyp`) is
discharged through Theorem `closure` (`program_hyp_closure`). -/
theorem fjlt_total_admitted (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {s : FSort S} (hs : ∀ d, d ∈ s.decls → d ∈ p.decls) {a : Ann s} (t : Term (tsig S) ⟨s, a⟩)
    (E : FEnv S) (hE : EnvOK p.decls ⟨s, a⟩ E) :
    (∃ v, (fsrc p.decls).eval (Term.erase Ann Ok t) E v ∧ rng p.decls ⟨s, a⟩ E v) ∧
    ∃ v, (fsrc p.decls).eval (Term.erase Ann Ok t) E v ∧
      ∀ v', (fsrc p.decls).eval (Term.erase Ann Ok t) E v' → v' = v := by
  have H := program_hyp_closure p had
  have hD : dom p.decls ⟨s, a⟩ E :=
    dom_of ⟨hs, H.uniq, H.coh, H.wf, fun d h => H.total d (hs d h)⟩ hE
  have hd := tjlt_defined_all (Pf := p.decls) t E hD
  have ht := tjlt_total_all (Pf := p.decls) t E hD
  rw [show (tsrc p.decls).eval t = (fsrc p.decls).eval (Term.erase Ann Ok t) from
    eval_erase Ann Ok (fsrc p.decls) t] at hd ht
  exact ⟨hd, ht⟩


/-! ## Totality of a typed expression, with no term of `tsig` in the statement -/

/-- **A typed expression of an admitted program has exactly one value**, at
an environment that `EnvOK` admits, with each constraint of `Δ` given a record
variable in `DR`: the value of the rules, of its type, by Theorem `defined_all`
at the term of `tsig` that covers it (`cov_e`); and the term of `fsig` it
erases to has that value and no other (`fjlt_sv_all`). -/
theorem typed_value (p : Program S) {R : Ranking p.decls} (had : p.admitted R) {P : List (Decl S)}
    (hs : ∀ d, d ∈ P → d ∈ p.decls) {Δ : List (Constr S)} {DR : List (Constr S × TVar)}
    (hΔs : ∀ Q ∈ Δ, Q.Shaped) (hDR : ∀ Q ∈ Δ, ∃ a, (Q, a) ∈ DR) {Γ : Ctx S} {e : Expr S}
    {τ : Ty S} {G : List (Expr S)} (h : Typed P Δ Γ e τ) (hg : e.Guarded G) (θ : TSubst S)
    (η : Env S) (hE : EnvOK p.decls ⟨.expr P DR Γ, (e, τ, G)⟩ (θ, η)) :
    ∃ v, Eval p.decls η (e.subst θ) v ∧ VTy p.decls v (τ.subst θ) ∧
      (∀ v', Eval p.decls η (e.subst θ) v' → v' = v) ∧
      ∃ u : Term (fsig S) (.expr P DR Γ), ∀ w, (fsrc p.decls).eval u (θ, η) w ↔ w = v := by
  have hW : WF P := fun d hd => (program_hyp_closure p had).wf d (hs d hd)
  obtain ⟨t⟩ := cov_e hW hΔs hDR h hg
  obtain ⟨⟨v, hv, hvt, hev, hu⟩, ⟨w, _, hwu⟩⟩ := fjlt_total_admitted p had (s := .expr P DR Γ) hs t (θ, η) hE
  refine ⟨v, hev, hvt, hu, Term.erase (Sg := fsig S) Ann Ok t, fun w' => ⟨fun h => ?_, fun h => ?_⟩⟩
  · exact (hwu w' h).trans (hwu v hv).symm
  · subst h; exact hv

/-- **The clean case**: under no constraint, the conditions on the
environment are that its variables agree with the context and the divisors
of the guards are safe. -/
theorem typed_value_closed (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {P : List (Decl S)} (hs : ∀ d, d ∈ P → d ∈ p.decls) {Γ : Ctx S} {e : Expr S} {τ : Ty S}
    {G : List (Expr S)} (h : Typed P [] Γ e τ) (hg : e.Guarded G) (θ : TSubst S) (η : Env S)
    (hA : Agree p.decls η (Γ.substC θ)) (hG : GOK3 p.decls θ η G) :
    ∃ v, Eval p.decls η (e.subst θ) v ∧ VTy p.decls v (τ.subst θ) ∧
      (∀ v', Eval p.decls η (e.subst θ) v' → v' = v) ∧
      ∃ u : Term (fsig S) (.expr P [] Γ), ∀ w, (fsrc p.decls).eval u (θ, η) w ↔ w = v :=
  typed_value p had hs (Δ := []) (DR := []) (fun _ h => nomatch h) (fun _ h => nomatch h) h hg θ η
    ⟨fun _ _ h => (nomatch h), hA, hG⟩

theorem items_tests_ok : ∀ (is : List (Item S)) (pre : List (Decl S)), ItemsOK pre is →
    ∀ t ∈ Item.tests is, ∃ P, (∀ d, d ∈ P → d ∈ pre ++ Item.decls is) ∧ TestOK P t
  | [], _, _, _, ht => nomatch ht
  | .decl d :: is, pre, h, t, ht => by
    obtain ⟨P, hP, hT⟩ := items_tests_ok is (pre ++ [d]) h.2 t ht
    exact ⟨P, fun e he => by simpa [Item.decls] using hP e he, hT⟩
  | .test t' :: is, pre, h, t, ht => by
    rcases List.mem_cons.1 ht with rfl | ht
    · exact ⟨pre, fun e he => List.mem_append_left _ he, h.1⟩
    · obtain ⟨P, hP, hT⟩ := items_tests_ok is pre h.2 t ht
      exact ⟨P, fun e he => by simpa [Item.decls] using hP e he, hT⟩

/-- **Every test of an admitted program has exactly one value, `true` or
`false`**, with no hypothesis on the environment: at the empty environment
and no constraint, `EnvOK` holds outright. -/
theorem tests_value (p : Program S) {R : Ranking p.decls} (had : p.admitted R) :
    ∀ t ∈ Item.tests p.items, ∃ c, (c = S.tt ∨ c = S.ff) ∧ Eval p.decls [] t (.atom c) ∧
      ∀ v', Eval p.decls [] t v' → v' = .atom c := by
  intro t ht
  obtain ⟨P, hP, hT⟩ := items_tests_ok p.items [] had.ok t ht
  have hs : ∀ d, d ∈ P → d ∈ p.decls := fun d hd => by simpa [Program.decls] using hP d hd
  obtain ⟨v, hv, hvt, hu, _⟩ := typed_value_closed p had hs hT (had.guarded t ht) [] []
    (agree_nil _ _) (gok3_nil _ _ _)
  rw [Expr.subst_nil] at hv hu
  simp only [Ty.subst] at hvt
  obtain ⟨c, rfl, hc⟩ := vty_atom hvt
  exact ⟨c, S.bool_cases c hc, hv, hu⟩

/-! ## Criteria (C3) and (C4) at FJlt, all three properties at `tsig`

Agreement and one value are proved at `fsig`, definedness at `tsig`; the
first two transport to `tsig` along the refinement (`Adequate.refine`,
`PreservesSrc.refine`), where the three are one `FormOK`. -/

/-- **Every form of `tsig` meets (C3) and (C4)**: one value on `svDom` at the
sort refined and a value in `rng` on `dom`, which are (C3), and agreement in
the reading of `T`, which is (C4). -/
theorem tjlt_formOK (T : Target S) : ∀ {sa : (tsig S).Srt} (φ : (tsig S).Form sa),
    FormOK ((frd T Pf).refine Ann Ok) (fun sa => svDom Pf sa.1) (dom Pf) (rng Pf) φ :=
  fun {sa} φ => match sa, φ with
  | ⟨_, _⟩, φ =>
    ⟨PreservesSrc.refine (fjlt_singleValued (Pf := Pf) φ.1.1) φ rfl, tjlt_defined φ,
      Adequate.refine (fjlt_adequate T φ.1.1) φ rfl⟩

/-- Every term of `tsig` has at most one value, a value, exactly one, and
agrees with its translation, by `formOK_all`. -/
theorem tjlt_termOK (T : Target S) {sa : (tsig S).Srt} (t : Term (tsig S) sa) :
    TermOK ((frd T Pf).refine Ann Ok) (fun sa => svDom Pf sa.1) (dom Pf) (rng Pf) sa
      ((tsrc Pf).eval t) ((fcl S).refine Ann Ok |>.tr t) :=
  formOK_all _ _ _ _ (fun _ _ h => dom_sv h) (tjlt_formOK T) t

end Jlt.Defined
