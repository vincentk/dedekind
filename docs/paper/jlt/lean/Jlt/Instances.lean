import Jlt.Total
import Jlt.Conv

/-!
# Total templates

Theorems `thm:fjlt:templates` and `thm:fjlt:functions` of the paper
(`sections/2-fjlt.tex`), for the calculus of `Jlt.Featherweight`, with
templates, concepts and struct templates.

* `Program.admitted`: every condition of Table `tab:kernel-conditions`,
  among them `Unique3`, no struct and no concept declared twice
  ([basic.def.odr]/2).
  The theorems take an admitted program; their proofs use its rules and the
  rows read off the tree, `Unique3`, and `Coherent`, clause 2b over every
  pair of definitions one call can reach (`Picks`).
* `functions_total`, `templates_total`, `call_operators_total`,
  `struct_templates_total`: at any values of the types of its parameters a
  function, or an instance at types whose constraints are entailed, has
  exactly one value, of the type it returns.  The proof is by induction over
  the declarations in order (`decls_total3`); a template is total at its own
  position for every `σ̄` at which its constraints hold by their meaning
  (`Sem`), and a use entails them (`sem_ent`), so an instance at a type
  declared after the template is reached.  Uniqueness: the definition
  a typing picks is total; any other that applies agrees with it by 2b.
* `tests_boolean`: each test has exactly one value, `true` or `false`.
* `instance_typed`, `call_instance_typed`: the substitution lemma, an
  instance at closed formed types is typed as a function.
* `Program.admitted.written_applied`: the struct-template row, the row
  "struct template, written with its arguments" of Table `tab:transcription`
  (a struct template is always written with its type arguments), follows
  from the rules and the other rows.
* `Listings`: Listings 1 to 4, and the programs not printed, are admitted.
-/

set_option autoImplicit false

namespace Jlt.Featherweight

variable {S : Atoms}

/-! ## Lists -/

theorem lookup_map_snd {β γ : Type} (g : β → γ) (x : Name) :
    ∀ l : List (Name × β), (l.map (fun p => (p.1, g p.2))).lookup x = (l.lookup x).map g
  | [] => rfl
  | (k, b) :: l => by
    simp only [List.map]
    rw [lookup_cons, lookup_cons]
    by_cases e : x = k
    · simp [e]
    · simp [e, lookup_map_snd g x l]

theorem zip_map_right' {β γ : Type} (g : β → γ) : ∀ (xs : List Name) (ys : List β),
    xs.zip (ys.map g) = (xs.zip ys).map (fun p => (p.1, g p.2))
  | [], _ => rfl
  | _ :: _, [] => rfl
  | x :: xs, y :: ys => by
    simp only [List.map, List.zip_cons_cons]
    rw [zip_map_right' g xs ys]

theorem lookup_zip_some {β : Type} {α : Name} : ∀ {αs : List Name} {σs : List β},
    α ∈ αs → σs.length = αs.length → ∃ σ, (αs.zip σs).lookup α = some σ
  | [], _, h, _ => nomatch h
  | _ :: _, [], _, hl => by simp at hl
  | a :: αs, σ :: σs, h, hl => by
    simp only [List.zip_cons_cons]
    rw [lookup_cons]
    by_cases e : α = a
    · exact ⟨σ, by simp [e]⟩
    · simp only [e, ↓reduceIte]
      exact lookup_zip_some ((List.mem_cons.1 h).resolve_left e) (by simpa using hl)

theorem lookup_hd {β : Type} (x : Name) (b : β) (l : List (Name × β)) :
    ((x, b) :: l).lookup x = some b := by
  rw [lookup_cons]; simp

theorem lookup_tl {β : Type} {x k : Name} (b : β) (l : List (Name × β)) (h : x ≠ k) :
    ((k, b) :: l).lookup x = l.lookup x := by
  rw [lookup_cons]; simp [h]

/-! ## Substitution -/

theorem Ty.substL_eq (θ : TSubst S) : ∀ l : List (Ty S), Ty.substL θ l = l.map (Ty.subst θ)
  | [] => rfl
  | τ :: l => by simp only [Ty.substL, List.map]; rw [Ty.substL_eq θ l]

theorem Expr.substL_eq (θ : TSubst S) : ∀ l : List (Expr S), Expr.substL θ l = l.map (Expr.subst θ)
  | [] => rfl
  | e :: l => by simp only [Expr.substL, List.map]; rw [Expr.substL_eq θ l]

theorem Expr.substVarsL_eq (ρ : List (Name × Expr S)) :
    ∀ l : List (Expr S), Expr.substVarsL ρ l = l.map (Expr.substVars ρ)
  | [] => rfl
  | e :: l => by simp only [Expr.substVarsL, List.map]; rw [Expr.substVarsL_eq ρ l]

/-- Substitution composes, on a type formed over `αs`. -/
theorem Ty.subst_comp {P : List (Decl S)} {αs : List Name} {σs : List (Ty S)} (θ : TSubst S)
    (hl : σs.length = αs.length) {τ : Ty S} (h : TyOK P αs τ) :
    (τ.subst (TSubst.mk αs σs)).subst θ = τ.subst (TSubst.mk αs (σs.map (Ty.subst θ))) := by
  induction h with
  | var hα =>
    obtain ⟨σ, hσ⟩ := lookup_zip_some (β := Ty S) hα hl
    simp only [Ty.subst, TSubst.mk, hσ, zip_map_right', lookup_map_snd, Option.getD_some,
      Option.map_some]
  | atom => rfl
  | str _ => rfl
  | app _ _ _ ih =>
    simp only [Ty.subst, Ty.substL_eq, List.map_map]
    congr 1
    exact List.map_congr_left (fun σ hσ => ih σ hσ)

/-- A closed type is left as it is. -/
theorem Ty.subst_closed {P : List (Decl S)} (θ : TSubst S) {τ : Ty S} (h : TyOK P [] τ) :
    τ.subst θ = τ := by
  induction h with
  | var hα => exact nomatch hα
  | atom => rfl
  | str _ => rfl
  | app _ _ _ ih =>
    simp only [Ty.subst, Ty.substL_eq]
    congr 1
    have : _ = List.map id _ := List.map_congr_left (fun σ hσ => ih σ hσ)
    rw [this, List.map_id]

/-- A formed type is formed over more type parameters. -/
theorem TyOK.weaken {P : List (Decl S)} {αs βs : List Name} (hs : ∀ a ∈ αs, a ∈ βs) {τ : Ty S}
    (h : TyOK P αs τ) : TyOK P βs τ := by
  induction h with
  | var hα => exact .var (hs _ hα)
  | atom => exact .atom
  | str hm => exact .str hm
  | app hm hl _ ih => exact .app hm hl ih

/-- Putting closed formed types for type parameters keeps a type formed. -/
theorem TyOK.subst_formed {P P' : List (Decl S)} (hsub : ∀ d, d ∈ P → d ∈ P') {βs : List Name}
    {θ : TSubst S} (hθ : ∀ α t, θ.lookup α = some t → TyOK P' [] t) {τ : Ty S}
    (h : TyOK P βs τ) : TyOK P' βs (τ.subst θ) := by
  induction h with
  | @var α hα =>
    simp only [Ty.subst]
    cases hl : θ.lookup α with
    | none => exact .var hα
    | some t => exact (hθ α t hl).weaken (fun _ h => absurd h List.not_mem_nil)
  | atom => exact .atom
  | str hm => exact .str (hsub _ hm)
  | app hm hl _ ih =>
    simp only [Ty.subst, Ty.substL_eq]
    refine .app (hsub _ hm) (by simpa using hl) fun σ' hσ' => ?_
    obtain ⟨σ, hσm, rfl⟩ := List.mem_map.1 hσ'
    exact ih σ hσm

/-- An entry of `[σ̄/ᾱ]` is one of `σ̄`. -/
theorem lookup_zip_mem {β : Type} {α : Name} {t : β} : ∀ {αs : List Name} {σs : List β},
    (αs.zip σs).lookup α = some t → t ∈ σs
  | [], _, h => nomatch h
  | _ :: _, [], h => nomatch h
  | a :: αs, σ :: σs, h => by
    simp only [List.zip_cons_cons] at h
    rw [lookup_cons] at h
    by_cases e : α = a
    · simp [e] at h; exact h ▸ List.Mem.head _
    · simp only [e, ↓reduceIte] at h
      exact List.Mem.tail _ (lookup_zip_mem h)

theorem closed_map {P : List (Decl S)} (θ : TSubst S) {ps : List (Param S)}
    (h : ∀ p ∈ ps, TyOK P [] p.ty) : (ps.map Param.ty).map (Ty.subst θ) = ps.map Param.ty := by
  rw [List.map_map]
  exact List.map_congr_left (fun p hp => Ty.subst_closed θ (h p hp))

theorem closed_fields {P : List (Decl S)} (θ : TSubst S) {fs : List (Ty S × Name)}
    (h : ∀ f ∈ fs, TyOK P [] f.1) : (fs.map Prod.fst).map (Ty.subst θ) = fs.map Prod.fst := by
  rw [List.map_map]
  exact List.map_congr_left (fun f hf => Ty.subst_closed θ (h f hf))

mutual
theorem Ty.subst_nil : ∀ τ : Ty S, τ.subst [] = τ
  | .var _ => rfl
  | .atom _ => rfl
  | .str _ => rfl
  | .app O τs => by simp only [Ty.subst]; rw [Ty.substL_nil τs]
theorem Ty.substL_nil : ∀ τs : List (Ty S), Ty.substL [] τs = τs
  | [] => rfl
  | τ :: τs => by simp only [Ty.substL]; rw [Ty.subst_nil τ, Ty.substL_nil τs]
end

mutual
theorem Expr.subst_nil : ∀ e : Expr S, e.subst [] = e
  | .var _ => rfl
  | .const _ => rfl
  | .un u e => by simp only [Expr.subst]; rw [Expr.subst_nil e]
  | .bin o a b => by simp only [Expr.subst]; rw [Expr.subst_nil a, Expr.subst_nil b]
  | .pbin o a b => by simp only [Expr.subst]; rw [Expr.subst_nil a, Expr.subst_nil b]
  | .cond c a b => by
    simp only [Expr.subst]; rw [Expr.subst_nil c, Expr.subst_nil a, Expr.subst_nil b]
  | .call f ts es => by simp only [Expr.subst]; rw [Ty.substL_nil, Expr.substL_nil es]
  | .ocall τ e es => by
    simp only [Expr.subst]; rw [Ty.subst_nil, Expr.subst_nil e, Expr.substL_nil es]
  | .agg τ es => by simp only [Expr.subst]; rw [Ty.subst_nil, Expr.substL_nil es]
  | .mem τ e y => by simp only [Expr.subst]; rw [Ty.subst_nil, Expr.subst_nil e]
  | .cast τ e => by simp only [Expr.subst]; rw [Ty.subst_nil, Expr.subst_nil e]
  | .cid C σs b => by simp only [Expr.subst]; rw [Ty.substL_nil]
theorem Expr.substL_nil : ∀ es : List (Expr S), Expr.substL [] es = es
  | [] => rfl
  | e :: es => by simp only [Expr.substL]; rw [Expr.subst_nil e, Expr.substL_nil es]
end

theorem Param.subst_nil (p : Param S) : p.subst [] = p := by
  cases p; simp only [Param.subst, Ty.subst_nil]

theorem Param.subst_nil_map (ps : List (Param S)) : ps.map (Param.subst []) = ps := by
  have : ps.map (Param.subst []) = ps.map id := List.map_congr_left (fun p _ => Param.subst_nil p)
  rw [this, List.map_id]

theorem Step.subst_nil (s : Step S) : s.subst [] = s := by
  cases s <;> simp only [Step.subst, Expr.subst_nil]

theorem Body.subst_nil : ∀ B : Body S, B.subst [] = B
  | .decl τ x e B => by simp only [Body.subst]; rw [Ty.subst_nil, Expr.subst_nil, Body.subst_nil B]
  | .ret e => by simp only [Body.subst]; rw [Expr.subst_nil]
  | .ite c a b => by simp only [Body.subst]; rw [Expr.subst_nil, Expr.subst_nil, Expr.subst_nil]
  | .loop i n s x => by simp only [Body.subst]; rw [Step.subst_nil]

theorem Constr.subst_nil (Q : Constr S) : Q.subst [] = Q := by
  cases Q with
  | concept C τs => simp only [Constr.subst]; rw [Ty.substL_nil]
  | requires ps rs =>
    simp only [Constr.subst]
    rw [Param.subst_nil_map]
    have : rs.map (Req.subst []) = rs.map id := List.map_congr_left (fun r _ => by
      cases r; simp only [Req.subst, Expr.subst_nil, Ty.subst_nil, id])
    rw [this, List.map_id]

theorem fields_subst_nil (fs : List (Ty S × Name)) :
    (fs.map fun f => (f.1.subst [], f.2)) = fs := by
  have : (fs.map fun f => (f.1.subst [], f.2)) = fs.map id :=
    List.map_congr_left (fun f _ => by simp only [Ty.subst_nil, id])
  rw [this, List.map_id]

mutual
/-- Expressions put for variables, then types for type parameters. -/
theorem Expr.subst_substVars (θ : TSubst S) (ρ : List (Name × Expr S)) : ∀ e : Expr S,
    (e.substVars ρ).subst θ = (e.subst θ).substVars (ρ.map (fun p => (p.1, p.2.subst θ)))
  | .var x => by
    simp only [Expr.substVars, Expr.subst, lookup_map_snd]
    cases ρ.lookup x <;> rfl
  | .const _ => rfl
  | .un u e => by simp only [Expr.substVars, Expr.subst]; rw [Expr.subst_substVars θ ρ e]
  | .bin o a b => by
    simp only [Expr.substVars, Expr.subst]
    rw [Expr.subst_substVars θ ρ a, Expr.subst_substVars θ ρ b]
  | .pbin o a b => by
    simp only [Expr.substVars, Expr.subst]
    rw [Expr.subst_substVars θ ρ a, Expr.subst_substVars θ ρ b]
  | .cond c a b => by
    simp only [Expr.substVars, Expr.subst]
    rw [Expr.subst_substVars θ ρ c, Expr.subst_substVars θ ρ a, Expr.subst_substVars θ ρ b]
  | .call f ts es => by
    simp only [Expr.substVars, Expr.subst]; rw [Expr.substL_substVarsL θ ρ es]
  | .ocall τ e es => by
    simp only [Expr.substVars, Expr.subst]
    rw [Expr.subst_substVars θ ρ e, Expr.substL_substVarsL θ ρ es]
  | .agg τ es => by
    simp only [Expr.substVars, Expr.subst]; rw [Expr.substL_substVarsL θ ρ es]
  | .mem τ e y => by simp only [Expr.substVars, Expr.subst]; rw [Expr.subst_substVars θ ρ e]
  | .cast τ e => by simp only [Expr.substVars, Expr.subst]; rw [Expr.subst_substVars θ ρ e]
  | .cid _ _ _ => rfl
theorem Expr.substL_substVarsL (θ : TSubst S) (ρ : List (Name × Expr S)) : ∀ es : List (Expr S),
    Expr.substL θ (Expr.substVarsL ρ es) =
      Expr.substVarsL (ρ.map (fun p => (p.1, p.2.subst θ))) (Expr.substL θ es)
  | [] => rfl
  | e :: es => by
    simp only [Expr.substVarsL, Expr.substL]
    rw [Expr.subst_substVars θ ρ e, Expr.substL_substVarsL θ ρ es]
end

/-! ## Required expressions -/

theorem ReqShape.subst_comp {P : List (Decl S)} {αs : List Name} {σs : List (Ty S)}
    (θ : TSubst S) (hl : σs.length = αs.length) {ps : List (Param S)}
    (hps : ∀ p ∈ ps, TyOK P αs p.ty) {r : Expr S} (h : ReqShape ps r) :
    (r.subst (TSubst.mk αs σs)).subst θ = r.subst (TSubst.mk αs (σs.map (Ty.subst θ))) := by
  unfold ReqShape at h
  split at h
  · rfl
  · rfl
  · obtain ⟨rfl, rfl⟩ := h
    simp only [Expr.subst, Ty.substL_eq, Expr.substL_eq, List.map_map]
    congr 1
    · exact List.map_congr_left (fun p hp => Ty.subst_comp θ hl (hps p hp))
  · obtain ⟨p, rest, rfl, rfl, rfl, rfl⟩ := h
    simp only [Expr.subst, Expr.substL_eq, List.map_map]
    rw [Ty.subst_comp θ hl (hps p (List.mem_cons_self ..))]
    rfl
  · exact h.elim


theorem names_subst (θ : TSubst S) (ps : List (Param S)) :
    (ps.map (Param.subst θ)).map Param.name = ps.map Param.name := by
  rw [List.map_map]; rfl

theorem tys_subst (θ : TSubst S) (ps : List (Param S)) :
    (ps.map (Param.subst θ)).map Param.ty = (ps.map Param.ty).map (Ty.subst θ) := by
  rw [List.map_map, List.map_map]; rfl

theorem vars_subst (θ : TSubst S) (ps : List (Param S)) :
    (ps.map fun p => (Expr.var p.name : Expr S)).map (Expr.subst θ) =
      (ps.map (Param.subst θ)).map fun p => Expr.var p.name := by
  rw [List.map_map, List.map_map]; rfl

theorem ReqShape.subst (θ : TSubst S) {ps : List (Param S)} {r : Expr S} (h : ReqShape ps r) :
    ReqShape (ps.map (Param.subst θ)) (r.subst θ) := by
  unfold ReqShape at h
  split at h
  · simp only [Expr.subst, ReqShape]; rw [names_subst]; exact h
  · simp only [Expr.subst, ReqShape]; rw [names_subst]; exact h
  · obtain ⟨rfl, rfl⟩ := h
    simp only [Expr.subst, ReqShape, Ty.substL_eq, Expr.substL_eq]
    exact ⟨(tys_subst θ ps).symm, vars_subst θ ps⟩
  · obtain ⟨p, rest, rfl, rfl, rfl, rfl⟩ := h
    simp only [Expr.subst, ReqShape, Expr.substL_eq, List.map]
    exact ⟨_, _, rfl, rfl, rfl, vars_subst θ rest⟩
  · exact h.elim

theorem guardedL_vars (G : List (Expr S)) :
    ∀ ps : List (Param S), Expr.GuardedL G (ps.map fun p => Expr.var p.name)
  | [] => trivial
  | _ :: ps => ⟨trivial, guardedL_vars G ps⟩

theorem ReqShape.guarded {ps : List (Param S)} {r : Expr S} (h : ReqShape ps r) : r.Guarded [] := by
  unfold ReqShape at h
  split at h
  · exact trivial
  · exact ⟨trivial, trivial⟩
  · obtain ⟨rfl, rfl⟩ := h; exact guardedL_vars _ _
  · obtain ⟨p, rest, rfl, rfl, rfl, rfl⟩ := h; exact ⟨trivial, guardedL_vars _ _⟩
  · exact h.elim

/-- The constraints of clause 2a: a `requires` has distinct parameters and
required expressions of the shape `ReqShape`. -/
def Constr.Shaped : Constr S → Prop
  | .concept _ _ => True
  | .requires ps rs => (ps.map Param.name).Nodup ∧ ∀ r ∈ rs, ReqShape ps r.expr

theorem QOK.shaped {P : List (Decl S)} {αs : List Name} {Q : Constr S} (h : QOK P αs Q) :
    Q.Shaped := by
  cases h with
  | concept _ _ _ => trivial
  | requires hnd _ hrs => exact ⟨hnd, fun r hr => (hrs r hr).2⟩

theorem Constr.Shaped.subst (θ : TSubst S) {Q : Constr S} (h : Q.Shaped) : (Q.subst θ).Shaped := by
  cases Q with
  | concept => trivial
  | requires ps rs =>
    obtain ⟨hnd, hrs⟩ := h
    refine ⟨by rw [names_subst]; exact hnd, fun r hr => ?_⟩
    obtain ⟨r0, hr0, rfl⟩ := List.mem_map.1 hr
    exact ReqShape.subst θ (hrs r0 hr0)

theorem shaped_map {P : List (Decl S)} {αs : List Name} {Qs : List (Constr S)} (θ : TSubst S)
    (h : ∀ Q ∈ Qs, QOK P αs Q) : ∀ Q ∈ Qs.map (Constr.subst θ), Q.Shaped := by
  intro Q hQ
  obtain ⟨Q0, hQ0, rfl⟩ := List.mem_map.1 hQ
  exact (h Q0 hQ0).shaped.subst θ

theorem Constr.subst_comp {P : List (Decl S)} {αs : List Name} {σs : List (Ty S)} (θ : TSubst S)
    (hl : σs.length = αs.length) {Q : Constr S} (h : QOK P αs Q) :
    (Q.subst (TSubst.mk αs σs)).subst θ = Q.subst (TSubst.mk αs (σs.map (Ty.subst θ))) := by
  cases h with
  | concept _ _ hσs =>
    simp only [Constr.subst, Ty.substL_eq, List.map_map]
    congr 1
    exact List.map_congr_left (fun σ hσ => Ty.subst_comp θ hl (hσs σ hσ))
  | requires _ hps hrs =>
    simp only [Constr.subst, List.map_map]
    congr 1
    · exact List.map_congr_left (fun p hp => by
        simp only [Function.comp, Param.subst]; rw [Ty.subst_comp θ hl (hps p hp)])
    · exact List.map_congr_left (fun r hr => by
        simp only [Function.comp, Req.subst]
        rw [Ty.subst_comp θ hl (hrs r hr).1, ReqShape.subst_comp θ hl hps (hrs r hr).2])

/-! ## Contexts -/

/-- `Γ[σ̄/ᾱ]` -/
def Ctx.substC (θ : TSubst S) (Γ : Ctx S) : Ctx S := Γ.map (fun p => (p.1, p.2.subst θ))

theorem lookup_substC {θ : TSubst S} {Γ : Ctx S} {x : Name} {τ : Ty S} (h : Γ.lookup x = some τ) :
    (Γ.substC θ).lookup x = some (τ.subst θ) := by
  simp only [Ctx.substC, lookup_map_snd, h, Option.map_some]

theorem ctx_subst (θ : TSubst S) (ps : List (Param S)) :
    ctx (ps.map (Param.subst θ)) = (ctx ps).substC θ := by
  simp only [ctx, Ctx.substC, List.map_map]; rfl

theorem fieldCtx_subst (θ : TSubst S) (fs : List (Ty S × Name)) :
    fieldCtx (fs.map fun f => (f.1.subst θ, f.2)) = (fieldCtx fs).substC θ := by
  simp only [fieldCtx, Ctx.substC, List.map_map]; rfl

theorem substC_append (θ : TSubst S) (Γ Γ' : Ctx S) :
    (Γ ++ Γ').substC θ = Γ.substC θ ++ Γ'.substC θ := by
  simp [Ctx.substC]

theorem substC_nil (Γ : Ctx S) : Γ.substC [] = Γ := by
  have : Γ.substC [] = Γ.map id := List.map_congr_left (fun p _ => by simp [Ty.subst_nil])
  rw [this, List.map_id]

theorem fieldTy_mem {y : Name} {τ : Ty S} :
    ∀ {fs : List (Ty S × Name)}, fieldTy fs y = some τ → (τ, y) ∈ fs
  | [], h => nomatch h
  | f :: fs, h => by
    by_cases e : f.2 = y
    · simp only [fieldTy, e, ↓reduceIte, Option.some.injEq] at h
      subst h; rw [← e]; exact List.mem_cons_self ..
    · simp only [fieldTy, e, ↓reduceIte] at h
      exact List.mem_cons_of_mem _ (fieldTy_mem h)

theorem fieldTy_map (θ : TSubst S) {y : Name} :
    ∀ fs : List (Ty S × Name), fieldTy (fs.map fun f => (f.1.subst θ, f.2)) y =
      (fieldTy fs y).map (Ty.subst θ)
  | [] => rfl
  | f :: fs => by
    by_cases e : f.2 = y
    · simp [fieldTy, e]
    · simp only [List.map, fieldTy, e, ↓reduceIte]; exact fieldTy_map θ fs

theorem fieldIdx_map (θ : TSubst S) {y : Name} :
    ∀ fs : List (Ty S × Name), fieldIdx (fs.map fun f => (f.1.subst θ, f.2)) y = fieldIdx fs y
  | [] => rfl
  | f :: fs => by
    by_cases e : f.2 = y
    · simp [fieldIdx, e]
    · simp only [List.map, fieldIdx, e, ↓reduceIte]; rw [fieldIdx_map θ fs]

theorem TArgs.length {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} :
    ∀ {es : List (Expr S)} {ts : List (Ty S)}, TArgs P Δ Γ es ts → es.length = ts.length
  | _, _, .nil => rfl
  | _, _, .cons _ h => by simp [TArgs.length h]

theorem VTys.length {P : List (Decl S)} :
    ∀ {vs : List (Value S)} {ts : List (Ty S)}, VTys P vs ts → vs.length = ts.length
  | _, _, .nil => rfl
  | _, _, .cons _ h => by simp [VTys.length h]

theorem vty_app {P : List (Decl S)} {v : Value S} {O : Name} {σs : List (Ty S)}
    (h : VTy P v (.app O σs)) :
    ∃ vs hd fs c, v = .tuple vs ∧ Decl.struct (some hd) O fs c ∈ P ∧
      σs.length = hd.params.length ∧
      VTys P vs ((fs.map fun f => (f.1.subst (TSubst.mk hd.params σs), f.2)).map Prod.fst) := by
  cases h with
  | tupleApp hm hl hvs => exact ⟨_, _, _, _, rfl, hm, hl, hvs⟩


/-! ## The hypotheses on the program -/

/-- C++ forbids defining a class or a concept twice: two structs (struct
templates) of one name are one declaration, and so are two concepts of one
name ([basic.def.odr]/2). -/
structure Unique3 (P : List (Decl S)) : Prop where
  struct : ∀ {h h' : Option (Header S)} {O : Name} {fs fs' : List (Ty S × Name)}
    {c c' : Option (CallOp S)},
    Decl.struct h O fs c ∈ P → Decl.struct h' O fs' c' ∈ P → h = h' ∧ fs = fs' ∧ c = c'
  concept : ∀ {αs αs' : List Name} {C : Name} {Qs Qs' : List (Constr S)},
    Decl.concept αs C Qs ∈ P → Decl.concept αs' C Qs' ∈ P → αs = αs' ∧ Qs = Qs'

theorem Unique3.mono {P Q : List (Decl S)} (hs : ∀ d, d ∈ P → d ∈ Q) (hU : Unique3 Q) : Unique3 P :=
  ⟨fun h1 h2 => hU.struct (hs _ h1) (hs _ h2), fun h1 h2 => hU.concept (hs _ h1) (hs _ h2)⟩

/-- A definition that E-Call or E-Use can pick at a call `f(ē)` annotated
`ts`, by its parameters and its body: a function whose parameter types are
`ts`, or the instance of a template at some `σ̄` whose parameter types are
`ts`. -/
def Picks (P : List (Decl S)) (f : Name) (ts : List (Ty S)) (ps : List (Param S)) (B : Body S) :
    Prop :=
  (∃ τ, Decl.func none τ f ps B ∈ P ∧ ts = ps.map Param.ty) ∨
  (∃ (h : Header S) (τ₀ : Ty S) (ps₀ : List (Param S)) (B₀ : Body S) (σs : List (Ty S)) (τ : Ty S),
    Decl.func (some h) τ₀ f ps₀ B₀ ∈ P ∧
    (Decl.func (some h) τ₀ f ps₀ B₀).inst σs = some (.func none τ f ps B) ∧ ts = ps.map Param.ty)

/-- **Clause 2b** of Table `tab:kernel-conditions`: "Two definitions of a
name give the same result at any arguments that both accept by number and by
type, whether or not their constraints hold there."  Two definitions that
apply at `f(ē)` annotated `ts` (`Picks`), and that differ, give the same value
at any values `v̄` of the types `ts` at which both have one. -/
def Coherent (P : List (Decl S)) : Prop :=
  ∀ {f : Name} {ts : List (Ty S)} {ps₁ : List (Param S)} {B₁ : Body S} {ps₂ : List (Param S)}
    {B₂ : Body S} {vs : List (Value S)} {v₁ v₂ : Value S},
    Picks P f ts ps₁ B₁ → Picks P f ts ps₂ B₂ → (ps₁, B₁) ≠ (ps₂, B₂) → VTys P vs ts →
    EBody P (bindParams ps₁ vs) B₁ v₁ → EBody P (bindParams ps₂ vs) B₂ v₂ → v₁ = v₂

/-- Each declaration is ok in some declarations: what the proof reads off it
is that its types are formed over its own parameters. -/
def WF (P : List (Decl S)) : Prop := ∀ d ∈ P, ∃ P', DeclOK P' d

/-! ## The rows of clause 2b on result types

`T_Call` and `T_Use` type a call `f(ē)` annotated `ts` by any function or
template of name `f` whose parameter types (at some `σ̄`) are `ts`, at that
definition's result type, and T-Req types an expression at a requirement.
`Coherent` asks that two such definitions give the same value; `OneType` and
`OneReq` ask that they give the same type (`Jlt.OneType` proves what they
give). -/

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

/-! ## Clause 2b at a converted argument

An integer literal of type `int` may stand where the standard converts it to
another integral type, if its value fits there, and an expression of an
integral atom where the standard converts it to an integral atom that
represents each of its values (`Atoms.Widens`, Table `tab:transcription`):
there a function declared at that type is viable ([over.best.ics.general]/6).  The
resolved program writes the literal as the constant at the type of the
definition the standard selects, the expression as the cast to it
(`Typed.T_Widen`), and an argument that needs no conversion as it is, so that
the annotation of the call is the parameter types of the definition selected
([over.ics.rank]/3.2.2, /4: an exact match is better than a promotion, which
is better than a conversion).  `Coherent`, which compares
definitions at equal argument types, therefore compares one at `int`, or at
an atom, with one at another integral atom nowhere.  `CoherentSq` compares
them at the values both represent: the results commute with the conversion
(the square), and the conversion of the results is injective, so that it does
not make two results one.  At a converted value both represent every value of
the first.  A parameter whose type names a type parameter converts nothing,
the argument deduces the type there ([temp.deduct.call]/1): the instance of a
template at an atom is compared with a definition declared at another atom,
not the other way.  `Jlt.Admitted` states clause 2b from it and `Coherent`
(`Program.admitted.clause2b`). -/

/-- A definition of `f` with the declared parameters `ps`: a function of
result type `τ` and body `B` (`θ` empty), or a template whose instance at some
`σ̄`, as many as its parameters, has the result type `τ` and the body `B`
(`θ` maps its parameters to `σ̄`).  The parameter types of the instance are
`instTys θ ps`.  As `Picks`, the constraints are not asked. -/
def Defines (P : List (Decl S)) (f : Name) (θ : TSubst S) (ps : List (Param S)) (τ : Ty S)
    (B : Body S) : Prop :=
  (Decl.func none τ f ps B ∈ P ∧ θ = []) ∨
  (∃ (αs : List Name) (Qs : List (Constr S)) (τ₀ : Ty S) (B₀ : Body S) (σs : List (Ty S)),
    Decl.func (some ⟨αs, Qs⟩) τ₀ f ps B₀ ∈ P ∧ σs.length = αs.length ∧
    θ = TSubst.mk αs σs ∧ τ = τ₀.subst θ ∧ B = B₀.subst θ)

/-- The parameter types of the declared parameters `ps` at `θ`. -/
abbrev instTys (θ : TSubst S) (ps : List (Param S)) : List (Ty S) := ps.map fun p => p.ty.subst θ

/-- An argument of the atom `a` may stand at a parameter of the atom `b` by a
conversion that FJlt admits: a literal of the literal's type `int` whose value
the other integral atom `b` represents, or any value of `a` where `b`
represents every value of `a` (`Atoms.Widens`). -/
def Atoms.ConvAdm (S : Atoms) (a b : S.A) : Prop :=
  (a = S.lit ∧ b ≠ S.lit ∧ S.integral b = true) ∨ S.Widens a b

theorem Atoms.ConvAdm.integral {a b : S.A} (h : S.ConvAdm a b) :
    S.integral a = true ∧ S.integral b = true := by
  rcases h with ⟨rfl, -, hb⟩ | ⟨ha, hb, -⟩
  · exact ⟨S.lit_integral, hb⟩
  · exact ⟨ha, hb⟩

/-- The parameter `p` at `θ₁` is of an atom `a`, `q` is declared at an atom
`b`, and an argument of `a` may stand at `b` (`Atoms.ConvAdm`): a converted
argument may stand at both. -/
def Param.ConvTo (θ₁ : TSubst S) (p q : Param S) : Prop :=
  ∃ a b, p.ty.subst θ₁ = .atom a ∧ q.ty = .atom b ∧ S.ConvAdm a b

/-- The parameters `ps₁` (at `θ₁`) and `ps₂` (at `θ₂`), as many, are at each
position at the same type, or the first at an atom whose argument converts to
the atom the second is declared at (`Param.ConvTo`). -/
inductive SqRel (θ₁ θ₂ : TSubst S) : List (Param S) → List (Param S) → Prop
  | nil : SqRel θ₁ θ₂ [] []
  | cons {p q : Param S} {ps qs : List (Param S)} :
      (p.ty.subst θ₁ = q.ty.subst θ₂ ∨ Param.ConvTo θ₁ p q) → SqRel θ₁ θ₂ ps qs →
      SqRel θ₁ θ₂ (p :: ps) (q :: qs)

/-- The values `vs`, each converted to its type in `ts`: at the type of the
value, the value. -/
def convs (vs : List (Value S)) (ts : List (Ty S)) : List (Value S) :=
  List.zipWith Value.conv vs ts

/-- The value `v` is represented at `τ`: at an atom by a value that denotes
the same integer (`Atoms.Rep`); at any other type always. -/
def Value.Rep : Value S → Ty S → Prop
  | .atom c, .atom b => S.Rep c b
  | _, _ => True

/-- `Value.Rep`, position by position: the shared values. -/
def Value.Reps : List (Value S) → List (Ty S) → Prop
  | v :: vs, t :: ts => v.Rep t ∧ Value.Reps vs ts
  | _, _ => True

/-- The result types: the same, or two integral atoms, the conversion from
the first to the second injective. -/
def ResConv (τ₁ τ₂ : Ty S) : Prop :=
  τ₁ = τ₂ ∨ ∃ a b, τ₁ = .atom a ∧ τ₂ = .atom b ∧ S.integral a = true ∧ S.integral b = true ∧
    S.ConvInj a b

/-- **Clause 2b at a converted argument** (Table `tab:kernel-conditions`):
"Where one definition of a name takes an atom at some positions, whose
arguments convert to another integral atom that another definition takes
there (a literal of type `int` whose value fits, or any value, where the
conversion does not narrow), and the two agree elsewhere, the result type of
the one converts injectively to that of the other, and at arguments the other
represents, the other at the converted arguments gives the result of the one,
converted, whether or not their constraints hold there." -/
def CoherentSq (P : List (Decl S)) : Prop :=
  ∀ {f : Name} {θ₁ : TSubst S} {ps₁ : List (Param S)} {τ₁ : Ty S} {B₁ : Body S}
    {θ₂ : TSubst S} {ps₂ : List (Param S)} {τ₂ : Ty S} {B₂ : Body S},
    Defines P f θ₁ ps₁ τ₁ B₁ → Defines P f θ₂ ps₂ τ₂ B₂ → SqRel θ₁ θ₂ ps₁ ps₂ →
    instTys θ₁ ps₁ ≠ instTys θ₂ ps₂ →
    ResConv τ₁ τ₂ ∧
    ∀ {vs : List (Value S)} {v₁ v₂ : Value S}, VTys P vs (instTys θ₁ ps₁) →
      Value.Reps vs (instTys θ₂ ps₂) → EBody P (bindParams ps₁ vs) B₁ v₁ →
      EBody P (bindParams ps₂ (convs vs (instTys θ₂ ps₂))) B₂ v₂ → v₂ = v₁.conv τ₂

/-- A position at which `p` is declared at an integral atom, or at a type
parameter, and `q` at another integral atom: where `Param.ConvTo` may hold at
some `θ₁`.  `Atoms.Widens` is not decided for an abstract signature, so any
two integral atoms are counted. -/
def Param.mayConv (p q : Param S) : Bool :=
  match p.ty, q.ty with
  | .atom a, .atom b => !decide (a = b) && S.integral a && S.integral b
  | .var _, .atom b => S.integral b
  | _, _ => false

/-- Where the position may not convert (`Param.mayConv`), a conversion from
`p` to `q` is at one type. -/
theorem Param.ConvTo.eq {θ₁ θ₂ : TSubst S} {p q : Param S} (h : Param.ConvTo θ₁ p q)
    (hm : Param.mayConv p q = false) : p.ty.subst θ₁ = q.ty.subst θ₂ := by
  obtain ⟨a, b, ha, hb, hc⟩ := h
  obtain ⟨hia, hib⟩ := hc.integral
  rcases p with ⟨_, ty, _⟩
  rcases q with ⟨_, qt, _⟩
  simp only at ha hb hm ⊢
  subst hb
  cases ty with
  | atom a' =>
    simp only [Ty.subst, Ty.atom.injEq] at ha
    subst ha
    simp only [Param.mayConv, hia, hib, Bool.and_true, Bool.not_eq_false',
      decide_eq_true_eq] at hm
    subst hm; rfl
  | var _ => simp [Param.mayConv, hib] at hm
  | str _ => simp [Ty.subst] at ha
  | app _ _ => simp [Ty.subst] at ha

/-- Some position that `Param.mayConv`. -/
def Param.anyConv : List (Param S) → List (Param S) → Bool
  | p :: ps, q :: qs => p.mayConv q || anyConv ps qs
  | _, _ => false

/-- Where no position may convert, related parameters are at the same
types. -/
theorem SqRel.tys {θ₁ θ₂ : TSubst S} :
    ∀ {ps qs : List (Param S)}, SqRel θ₁ θ₂ ps qs → Param.anyConv ps qs = false →
      instTys θ₁ ps = instTys θ₂ qs
  | _, _, .nil, _ => rfl
  | _, _, .cons h hs, ha => by
    simp only [Param.anyConv, Bool.or_eq_false_iff] at ha
    simp only [List.map, List.cons.injEq]
    exact ⟨h.elim id fun hc => hc.eq ha.1, hs.tys ha.2⟩

theorem Defines.mem {P : List (Decl S)} {f : Name} {θ : TSubst S} {ps : List (Param S)}
    {τ : Ty S} {B : Body S} : Defines P f θ ps τ B →
      ∃ (hd : Option (Header S)) (τ₀ : Ty S) (B₀ : Body S), Decl.func hd τ₀ f ps B₀ ∈ P
  | .inl ⟨hm, _⟩ => ⟨_, _, _, hm⟩
  | .inr ⟨_, _, _, _, _, hm, _⟩ => ⟨_, _, _, hm⟩

/-- **A sufficient condition for `CoherentSq`**: no two definitions of a
name differ at a parameter by an integral atom, or a type parameter, against
another integral atom. -/
def OneShape (P : List (Decl S)) : Prop :=
  ∀ {h h' : Option (Header S)} {τ τ' : Ty S} {f : Name} {ps ps' : List (Param S)} {B B' : Body S},
    Decl.func h τ f ps B ∈ P → Decl.func h' τ' f ps' B' ∈ P → Param.anyConv ps ps' = false

theorem coherentSq_of_shape {P : List (Decl S)} (hS : OneShape P) : CoherentSq P :=
  fun h1 h2 hr hne => by
    obtain ⟨_, _, _, m1⟩ := h1.mem
    obtain ⟨_, _, _, m2⟩ := h2.mem
    exact absurd (hr.tys (hS m1 m2)) hne

/-- `OneShape`, decided. -/
def oneShapeCheck (P : List (Decl S)) : Bool :=
  P.all fun d => P.all fun d' =>
    match d, d' with
    | .func _ _ f ps _, .func _ _ f' ps' _ => !decide (f = f') || !Param.anyConv ps ps'
    | _, _ => true

theorem oneShape_of_check {P : List (Decl S)} (h : oneShapeCheck P = true) : OneShape P := by
  intro _ _ _ _ f ps ps' _ _ m1 m2
  have h1 := List.all_eq_true.1 h _ m1
  have h2 := List.all_eq_true.1 h1 _ m2
  simp only [Bool.or_eq_true, Bool.not_eq_true', decide_eq_false_iff_not] at h2
  rcases h2 with h2 | h2
  · exact (h2 trivial).elim
  · exact h2

/-- `ObjReturns P σ ts τ`: the call operator of the struct (or struct template
instance) `σ` accepts the argument types `ts` and gives `τ`; as `Returns`,
for `T_Obj` and `T_ObjUse`. -/
def ObjReturns (P : List (Decl S)) (σ : Ty S) (ts : List (Ty S)) (τ : Ty S) : Prop :=
  (∃ (O : Name) (fs : List (Ty S × Name)) (ps : List (Param S)) (B : Body S),
    σ = .str O ∧ Decl.struct none O fs (some ⟨τ, ps, B⟩) ∈ P ∧ ts = ps.map Param.ty) ∨
  (∃ (O : Name) (σs : List (Ty S)) (αs : List Name) (Qs : List (Constr S))
      (fs : List (Ty S × Name)) (τ₀ : Ty S) (ps : List (Param S)) (B : Body S),
    σ = .app O σs ∧ Decl.struct (some ⟨αs, Qs⟩) O fs (some ⟨τ₀, ps, B⟩) ∈ P ∧
    σs.length = αs.length ∧ ts = ps.map (fun p => p.ty.subst (TSubst.mk αs σs)) ∧
    τ = τ₀.subst (TSubst.mk αs σs))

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

/-! ## The struct-template row

The row "struct template, written with its arguments" of Table
`tab:transcription`: a struct template is always written with its type
arguments.

The types *written* in a program are collected below: the declared type of a
local, the type of an aggregate `τ{ē}`, the target of a cast, the arguments
of a concept-id, the types of parameters, results, fields and requirements.
The annotations of the resolved tree (`call f ts`, `ocall τ`, `mem τ`) are
not written in the source and are left out. -/

mutual
/-- The struct `O` occurs unapplied, as `.str O`, in a type. -/
def Ty.Bare (O : Name) : Ty S → Prop
  | .var _ => False
  | .atom _ => False
  | .str O' => O' = O
  | .app _ τs => Ty.BareL O τs
def Ty.BareL (O : Name) : List (Ty S) → Prop
  | [] => False
  | τ :: τs => τ.Bare O ∨ Ty.BareL O τs
end

mutual
/-- The types written in an expression. -/
def Expr.written : Expr S → List (Ty S)
  | .var _ => []
  | .const _ => []
  | .un _ e => e.written
  | .bin _ a b => a.written ++ b.written
  | .pbin _ a b => a.written ++ b.written
  | .cond c a b => c.written ++ a.written ++ b.written
  | .call _ _ es => Expr.writtenL es
  | .ocall _ e es => e.written ++ Expr.writtenL es
  | .agg τ es => τ :: Expr.writtenL es
  | .mem _ e _ => e.written
  | .cast τ e => τ :: e.written
  | .cid _ σs _ => σs
def Expr.writtenL : List (Expr S) → List (Ty S)
  | [] => []
  | e :: es => e.written ++ Expr.writtenL es
end

def Step.written : Step S → List (Ty S)
  | .assign _ e => e.written
  | .ite c _ a _ b => c.written ++ a.written ++ b.written

def Body.written : Body S → List (Ty S)
  | .decl τ _ e B => τ :: e.written ++ B.written
  | .ret e => e.written
  | .ite c a b => c.written ++ a.written ++ b.written
  | .loop _ _ s _ => s.written

def Constr.written : Constr S → List (Ty S)
  | .concept _ τs => τs
  | .requires ps rs => ps.map Param.ty ++ rs.flatMap fun r => r.ty :: r.expr.written

def Header.written (h : Header S) : List (Ty S) := h.reqs.flatMap Constr.written

/-- The signature of a call operator, its result and parameter types. -/
def CallOp.sig (c : CallOp S) : List (Ty S) := c.ret :: c.params.map Param.ty

def Decl.written : Decl S → List (Ty S)
  | .concept _ _ Qs => Qs.flatMap Constr.written
  | .func h τ _ ps B => ((h.map Header.written).getD []) ++ τ :: ps.map Param.ty ++ B.written
  | .struct h _ fs c =>
    ((h.map Header.written).getD []) ++ fs.map Prod.fst ++
      ((c.map fun c => c.sig ++ c.body.written).getD [])

def Item.written : Item S → List (Ty S)
  | .decl d => d.written
  | .test t => t.written

/-- The types written in a program. -/
def Program.written (p : Program S) : List (Ty S) := p.items.flatMap Item.written

/-- **The struct-template row** ("struct template, written with its
arguments", Table `tab:transcription`): a struct template is always written
with its type arguments, no type written in the program names a struct template
unapplied.  It is not a field of `Program.admitted`: the rules and the other
rows give it (`Program.admitted.written_applied`). -/
def Program.StructRow (p : Program S) : Prop :=
  ∀ (h : Header S) (O : Name) (fs : List (Ty S × Name)) (c : Option (CallOp S)),
    Decl.struct (some h) O fs c ∈ p.decls → ∀ τ ∈ p.written, ¬ τ.Bare O

/-! ## The better-function row

Read as [over.match.best.general]/2 and /3: a viable function is the best
one if it is better than every other viable function; if exactly one is, it
is selected, otherwise the call is ill-formed.  How the standard decides
"better" ([over.match.best], [temp.func.order]) is not modelled: it is the
parameter `Ranking`, of which only asymmetry is asked (the standard does not
state transitivity).  `Jlt.Admitted` proves what the row gives. -/

/-- The best of the elements `C` under `r`: one of them, better than every
other one. -/
def IsBest {α : Type} (C : α → Prop) (r : α → α → Prop) (c : α) : Prop :=
  C c ∧ ∀ c', C c' → c' ≠ c → r c c'

/-- A candidate of a call: a declaration, with the template arguments `σ̄`
(empty for a function).  The pair tells apart two instances of one
template. -/
abbrev Cand (S : Atoms) := Decl S × List (Ty S)

/-- **Viable** at `f(ē)` annotated `ts`, at a call under no constraint: a
function of name `f` with parameter types `ts`, or the instance of a template
of name `f` at as many `σ̄` as it has parameters, with parameter types `ts`,
whose constraints hold there, `∅ ⊩ Q̄[σ̄/ᾱ]` (`EntAll P []`, as T-Use asks at
`Δ = ∅` and `templates_total` asks) ([over.match.viable]/3). -/
def Viable (P : List (Decl S)) (f : Name) (ts : List (Ty S)) (c : Cand S) : Prop :=
  c.1 ∈ P ∧
  ((∃ τ ps B, c.1 = .func none τ f ps B ∧ c.2 = [] ∧ ts = ps.map Param.ty) ∨
   (∃ (h : Header S) (τ : Ty S) (ps : List (Param S)) (B : Body S), c.1 = .func (some h) τ f ps B ∧ c.2.length = h.params.length ∧
      EntAll P [] (h.reqs.map (Constr.subst (TSubst.mk h.params c.2))) ∧
      ts = (ps.map (Param.subst (TSubst.mk h.params c.2))).map Param.ty))

/-- **The parameter "better"**, a relation on the viable candidates of a
call `f`, `ts`, asymmetric. -/
structure Ranking (P : List (Decl S)) where
  better : Name → List (Ty S) → Cand S → Cand S → Prop
  asymm : ∀ {f ts a b}, better f ts a b → ¬ better f ts b a

def Ranking.Best {P : List (Decl S)} (R : Ranking P) (f : Name) (ts : List (Ty S)) (c : Cand S) :
    Prop := IsBest (Viable P f ts) (R.better f ts) c

/-- **The better-function row**: wherever a call has a viable candidate, one
of them is better than every other one. -/
def OneBest {P : List (Decl S)} (R : Ranking P) : Prop :=
  ∀ f ts, (∃ c, Viable P f ts c) → ∃ c, R.Best f ts c

/-- The template header of a declaration, if it has one. -/
def Decl.header : Decl S → Option (Header S)
  | .func h _ _ _ _ => h
  | .struct h _ _ _ => h
  | .concept _ _ _ => none

/-! ## Admitted: every condition of Table `tab:kernel-conditions` -/

/-- **An admitted program**, a program of FJlt: the grammar (the type
`Program`), the static rules, and every condition of Table
`tab:kernel-conditions`, at the standard's ranking `R` of the viable
candidates of a call.  Each field, with its rows, the clause of a rule where
the table names one:

* `ok`: the static rules, each item among the declarations before it
  (`ItemsOK`).  They hold the rows written in the rules: a template's body
  uses a value of type `α` only through what its constraints name, and a
  template it calls requires no more (2a, `T_Use`); a required expression is
  one operator or one function applied to the parameters of its `requires`,
  in order, each once (2a, `ReqShape` in `QOK`); the constraints of a
  declaration stated as if by conjunction (2b, a list); a definition calls
  only definitions before it (3, `ItemsOK`); exact types; the cast (`Casts`).
* `cond`: a body assigns only to its own locals and to its parameters passed
  by value (1b); the variables of a loop (3); an operator with no value at a
  zero divisor is guarded (`Decl.Cond`).
* `guarded`: the guard row, for the tests (`Expr.Guarded`).
* `fresh`: a local has a name not in scope where it is declared
  (`Decl.Fresh`).
* `sat`: a concept that stands as an expression has closed types as its
  arguments, and there a constraint that the standard says is satisfied holds
  by the rules (`ItemsSat`).  At each use of a name a candidate is viable
  where its constraints hold by the rules (`Viable`), and that a constraint
  the standard says is satisfied holds there is the row of the table marked
  assumed, which no field states.
* `deducible`: every type parameter of a function template can be deduced
  from the types of its parameters (`Decl.Deducible`).
* `req`: a required expression calls only functions declared before it, and
  no function of such a name is declared after it (3, `ItemsReq`).
* `noSelf`: a required expression of a template does not call that template,
  which is not declared there (2a, `NoSelfReq`).
* `unique`: a struct and a concept are each defined once, which the standard
  asks ([basic.def.odr]/2) (`Unique3`).
* `oneReq`: where two requirements of a declaration accept the same argument
  types, they give the same result type (2b, `OneReq` at each template
  header).
* `oneBest`: among the definitions of a name that accept the same argument
  types and whose constraints hold there, one is better than each of the
  others (2b, `OneBest`).
* `oneType`: where two definitions of a name accept the same argument types,
  they give the same result type (2b, `OneType`).
* `coherent`: two definitions of a name give the same result at any arguments
  that both accept by number and by type, whether or not their constraints
  hold there (2b, `Coherent`).
* `coherentSq`: where one definition of a name takes an atom at a position,
  another takes another integral atom there, and an argument of the first
  converts to the second (a literal of type `int` that fits, or any value where
  the conversion does not narrow), the results commute with the conversion at
  the values both represent, and the conversion of the results is injective,
  whether or not their constraints hold there (2b, `CoherentSq`).

The first group of the table holds the rows of `cond`, `ok`, `noSelf`,
`oneReq` and `req` that name a clause; the second the rows that the rules
need to be the standard's; the third, coherence, those of `oneBest`,
`oneType`, `coherent` and `coherentSq`.

The integer-literal row, the row of an implicit conversion of a value
(`Atoms.Widens`, `Typed.T_Widen`) and the qualified-call row are readings of
the source and of the resolution, not conditions on the tree.  That a struct
template is written with its type arguments, which the table does not list,
follows from `ok`, `sat`, `deducible` and `unique`
(`Program.admitted.written_applied`). -/
structure Program.admitted (p : Program S) (R : Ranking p.decls) : Prop where
  ok : p.ok
  cond : ∀ d ∈ p.decls, d.Cond
  guarded : ∀ t ∈ Item.tests p.items, t.Guarded []
  fresh : ∀ d ∈ p.decls, d.Fresh
  sat : ItemsSat [] p.items
  deducible : ∀ d ∈ p.decls, d.Deducible
  req : ItemsReq [] p.items
  noSelf : NoSelfReq p.decls
  unique : Unique3 p.decls
  oneBest : OneBest R
  oneType : OneType p.decls
  oneReq : ∀ d ∈ p.decls, ∀ h, d.header = some h → OneReq p.decls h.reqs
  coherent : Coherent p.decls
  coherentSq : CoherentSq p.decls


/-! ## The struct-template row, a consequence of the rules

The types written in a program are formed: those of the declarations and of
the requirements by `TyOK` and `QOK`, the arguments of an aggregate
`O<σ̄>{ē}` by `T_AggUse`, those of a concept-id by `Expr.Sat`, and the
declared type of a local and the target of a cast are the type of an
expression, formed in turn.  A formed type names a struct template only
applied (`TyOK.str` asks for a struct, and `Unique3` makes it no template),
so the row holds in every program that meets the other conditions
(`Program.admitted.written_applied`).  The type of a call of a template
`f(ē)` is formed because its `σ̄` occur in the types of the arguments
(`Decl.Deducible`). -/

/-- Each declaration of a list that is ok in order is ok in declarations
among those before it. -/
theorem declsOK_mem : ∀ (ds pre : List (Decl S)), DeclsOK pre ds → ∀ d ∈ ds,
    ∃ P, (∀ x, x ∈ P → x ∈ pre ++ ds) ∧ DeclOK P d
  | [], _, _, _, h => nomatch h
  | d :: ds, pre, h, e, he => by
    rcases List.mem_cons.1 he with rfl | he
    · exact ⟨pre, fun x hx => List.mem_append_left _ hx, h.1⟩
    · obtain ⟨P, hP, hd⟩ := declsOK_mem ds (pre ++ [d]) h.2 e he
      exact ⟨P, fun x hx => by simpa using hP x hx, hd⟩

namespace StructRow

/-- No struct template of `Pf` occurs unapplied in `τ`. -/
def Applied (Pf : List (Decl S)) (τ : Ty S) : Prop :=
  ∀ (h : Header S) (O : Name) (fs : List (Ty S × Name)) (c : Option (CallOp S)),
    Decl.struct (some h) O fs c ∈ Pf → ¬ τ.Bare O

theorem bareL_iff {O : Name} : ∀ {τs : List (Ty S)}, Ty.BareL O τs ↔ ∃ τ ∈ τs, τ.Bare O
  | [] => by simp [Ty.BareL]
  | τ :: τs => by
    simp only [Ty.BareL]
    rw [bareL_iff]
    constructor
    · rintro (h | ⟨σ, hσ, h⟩)
      · exact ⟨τ, List.Mem.head _, h⟩
      · exact ⟨σ, List.Mem.tail _ hσ, h⟩
    · rintro ⟨σ, hσ, h⟩
      rcases List.mem_cons.1 hσ with rfl | hσ
      · exact Or.inl h
      · exact Or.inr ⟨σ, hσ, h⟩

theorem applied_atom {Pf : List (Decl S)} (b : S.A) : Applied Pf (.atom b) :=
  fun _ _ _ _ _ h => by simp [Ty.Bare] at h

theorem applied_app {Pf : List (Decl S)} {O : Name} {σs : List (Ty S)} :
    Applied Pf (.app O σs) ↔ ∀ σ ∈ σs, Applied Pf σ := by
  constructor
  · intro h σ hσ h' O' fs c hm hb
    exact h h' O' fs c hm (by simp only [Ty.Bare]; exact bareL_iff.2 ⟨σ, hσ, hb⟩)
  · intro h h' O' fs c hm hb
    simp only [Ty.Bare] at hb
    obtain ⟨σ, hσ, hb⟩ := bareL_iff.1 hb
    exact h σ hσ h' O' fs c hm hb

/-- A formed type, in declarations among `Pf`, names a struct template of
`Pf` only applied. -/
theorem applied_of_ok {Pf P : List (Decl S)} (hU : Unique3 Pf) (hP : ∀ d, d ∈ P → d ∈ Pf)
    {αs : List Name} {τ : Ty S} (h : TyOK P αs τ) : Applied Pf τ := by
  induction h with
  | var => exact fun _ _ _ _ _ h => by simp [Ty.Bare] at h
  | atom => exact applied_atom _
  | str hm =>
    intro h O fs c hO hb
    simp only [Ty.Bare] at hb
    subst hb
    exact nomatch (hU.struct (hP _ hm) hO).1
  | app _ _ _ ih => exact applied_app.2 ih

mutual
theorem bare_subst (θ : TSubst S) (O : Name) : ∀ τ : Ty S, (τ.subst θ).Bare O →
    τ.Bare O ∨ ∃ α t, θ.lookup α = some t ∧ t.Bare O
  | .var α, h => by
    cases hl : θ.lookup α with
    | none => simp [Ty.subst, hl, Ty.Bare] at h
    | some t => simp only [Ty.subst, hl, Option.getD_some] at h; exact Or.inr ⟨α, t, hl, h⟩
  | .atom _, h => by simp [Ty.subst, Ty.Bare] at h
  | .str _, h => Or.inl (by simpa [Ty.subst] using h)
  | .app _ τs, h => by
    simp only [Ty.subst, Ty.Bare] at h ⊢
    exact bareL_subst θ O τs h
theorem bareL_subst (θ : TSubst S) (O : Name) : ∀ τs : List (Ty S),
    Ty.BareL O (Ty.substL θ τs) → Ty.BareL O τs ∨ ∃ α t, θ.lookup α = some t ∧ t.Bare O
  | [], h => by simp [Ty.substL, Ty.BareL] at h
  | τ :: τs, h => by
    simp only [Ty.substL, Ty.BareL] at h ⊢
    rcases h with h | h
    · rcases bare_subst θ O τ h with h | h
      · exact Or.inl (Or.inl h)
      · exact Or.inr h
    · rcases bareL_subst θ O τs h with h | h
      · exact Or.inl (Or.inr h)
      · exact Or.inr h
end

theorem applied_subst {Pf : List (Decl S)} {θ : TSubst S} {τ : Ty S} (h : Applied Pf τ)
    (hθ : ∀ α t, θ.lookup α = some t → Applied Pf t) : Applied Pf (τ.subst θ) := by
  intro hd O fs c hm hb
  rcases bare_subst θ O τ hb with hb | ⟨α, t, hl, hb⟩
  · exact h hd O fs c hm hb
  · exact hθ α t hl hd O fs c hm hb

mutual
theorem bare_of_occurs (θ : TSubst S) (O : Name) {α : Name} {t : Ty S}
    (hl : θ.lookup α = some t) (ht : t.Bare O) : ∀ τ : Ty S, τ.Occurs α → (τ.subst θ).Bare O
  | .var β, h => by
    simp only [Ty.Occurs] at h
    subst h
    simpa [Ty.subst, hl] using ht
  | .atom _, h => by simp [Ty.Occurs] at h
  | .str _, h => by simp [Ty.Occurs] at h
  | .app _ τs, h => by
    simp only [Ty.Occurs] at h
    simp only [Ty.subst, Ty.Bare]
    exact bareL_of_occurs θ O hl ht τs h
theorem bareL_of_occurs (θ : TSubst S) (O : Name) {α : Name} {t : Ty S}
    (hl : θ.lookup α = some t) (ht : t.Bare O) : ∀ τs : List (Ty S), Ty.OccursL α τs →
    Ty.BareL O (Ty.substL θ τs)
  | [], h => by simp [Ty.OccursL] at h
  | τ :: τs, h => by
    simp only [Ty.OccursL] at h
    simp only [Ty.substL, Ty.BareL]
    rcases h with h | h
    · exact Or.inl (bare_of_occurs θ O hl ht τ h)
    · exact Or.inr (bareL_of_occurs θ O hl ht τs h)
end

theorem lookup_zip_key {β : Type} {α : Name} {t : β} : ∀ {αs : List Name} {σs : List β},
    (αs.zip σs).lookup α = some t → α ∈ αs
  | [], _, h => nomatch h
  | _ :: _, [], h => nomatch h
  | a :: αs, σ :: σs, h => by
    simp only [List.zip_cons_cons] at h
    rw [lookup_cons] at h
    by_cases e : α = a
    · exact e ▸ List.Mem.head _
    · simp only [e, ↓reduceIte] at h
      exact List.Mem.tail _ (lookup_zip_key h)

theorem lookup_mem_name {β : Type} {x : Name} {t : β} : ∀ {l : List (Name × β)},
    l.lookup x = some t → (x, t) ∈ l
  | [], h => nomatch h
  | (k, b) :: l, h => by
    rw [lookup_cons] at h
    by_cases e : x = k
    · subst e
      simp at h
      subst h; exact List.Mem.head _
    · simp only [e, ↓reduceIte] at h
      exact List.Mem.tail _ (lookup_mem_name h)

/-- The entries of `[σ̄/ᾱ]`, at arguments that name no struct template
unapplied. -/
theorem applied_mk {Pf : List (Decl S)} {αs : List Name} {σs : List (Ty S)}
    (h : ∀ σ ∈ σs, Applied Pf σ) : ∀ α t, (TSubst.mk αs σs).lookup α = some t → Applied Pf t :=
  fun _ _ ht => h _ (lookup_zip_mem ht)

theorem writtenL_mem {t : Ty S} : ∀ {es : List (Expr S)}, t ∈ Expr.writtenL es →
    ∃ e ∈ es, t ∈ e.written
  | [], h => by simp [Expr.writtenL] at h
  | e :: es, h => by
    simp only [Expr.writtenL, List.mem_append] at h
    rcases h with h | h
    · exact ⟨e, List.Mem.head _, h⟩
    · obtain ⟨e', he', h'⟩ := writtenL_mem h
      exact ⟨e', List.Mem.tail _ he', h'⟩

theorem satL_mem {P : List (Decl S)} : ∀ {es : List (Expr S)}, Expr.SatL P es →
    ∀ e ∈ es, e.Sat P
  | [], _, _, h => nomatch h
  | _ :: _, h, _, .head _ => h.1
  | _ :: _, h, e, .tail _ he => satL_mem h.2 e he

mutual
/-- A type written in `e[ρ]` is written in `e` or in an expression put for
a variable, whose concept-ids then have their values. -/
theorem written_substVars {P : List (Decl S)} (ρ : List (Name × Expr S)) {t : Ty S} :
    ∀ e : Expr S, t ∈ (e.substVars ρ).written → (e.substVars ρ).Sat P →
      t ∈ e.written ∨ ∃ p ∈ ρ, t ∈ p.2.written ∧ p.2.Sat P
  | .var x, h, hs => by
    simp only [Expr.substVars] at h hs
    cases hl : ρ.lookup x with
    | none => simp [hl, Expr.written] at h
    | some e' =>
      simp only [hl, Option.getD_some] at h hs
      exact Or.inr ⟨(x, e'), lookup_mem_name hl, h, hs⟩
  | .const _, h, _ => by simp [Expr.substVars, Expr.written] at h
  | .un _ e, h, hs => by
    simp only [Expr.substVars, Expr.written, Expr.Sat] at h hs ⊢
    exact written_substVars ρ e h hs
  | .bin _ a b, h, hs => by
    simp only [Expr.substVars, Expr.written, Expr.Sat, List.mem_append] at h hs ⊢
    rcases h with h | h
    · rcases written_substVars ρ a h hs.1 with h | h
      · exact Or.inl (Or.inl h)
      · exact Or.inr h
    · rcases written_substVars ρ b h hs.2 with h | h
      · exact Or.inl (Or.inr h)
      · exact Or.inr h
  | .pbin _ a b, h, hs => by
    simp only [Expr.substVars, Expr.written, Expr.Sat, List.mem_append] at h hs ⊢
    rcases h with h | h
    · rcases written_substVars ρ a h hs.1 with h | h
      · exact Or.inl (Or.inl h)
      · exact Or.inr h
    · rcases written_substVars ρ b h hs.2 with h | h
      · exact Or.inl (Or.inr h)
      · exact Or.inr h
  | .cond c a b, h, hs => by
    simp only [Expr.substVars, Expr.written, Expr.Sat, List.mem_append] at h hs ⊢
    rcases h with (h | h) | h
    · rcases written_substVars ρ c h hs.1 with h | h
      · exact Or.inl (Or.inl (Or.inl h))
      · exact Or.inr h
    · rcases written_substVars ρ a h hs.2.1 with h | h
      · exact Or.inl (Or.inl (Or.inr h))
      · exact Or.inr h
    · rcases written_substVars ρ b h hs.2.2 with h | h
      · exact Or.inl (Or.inr h)
      · exact Or.inr h
  | .call _ _ es, h, hs => by
    simp only [Expr.substVars, Expr.written, Expr.Sat] at h hs ⊢
    exact writtenL_substVars ρ es h hs
  | .ocall _ e es, h, hs => by
    simp only [Expr.substVars, Expr.written, Expr.Sat, List.mem_append] at h hs ⊢
    rcases h with h | h
    · rcases written_substVars ρ e h hs.1 with h | h
      · exact Or.inl (Or.inl h)
      · exact Or.inr h
    · rcases writtenL_substVars ρ es h hs.2 with h | h
      · exact Or.inl (Or.inr h)
      · exact Or.inr h
  | .agg _ es, h, hs => by
    simp only [Expr.substVars, Expr.written, Expr.Sat, List.mem_cons] at h hs ⊢
    rcases h with h | h
    · exact Or.inl (Or.inl h)
    · rcases writtenL_substVars ρ es h hs with h | h
      · exact Or.inl (Or.inr h)
      · exact Or.inr h
  | .mem _ e _, h, hs => by
    simp only [Expr.substVars, Expr.written, Expr.Sat] at h hs ⊢
    exact written_substVars ρ e h hs
  | .cast _ e, h, hs => by
    simp only [Expr.substVars, Expr.written, Expr.Sat, List.mem_cons] at h hs ⊢
    rcases h with h | h
    · exact Or.inl (Or.inl h)
    · rcases written_substVars ρ e h hs with h | h
      · exact Or.inl (Or.inr h)
      · exact Or.inr h
  | .cid _ _ _, h, _ => by
    simp only [Expr.substVars, Expr.written] at h ⊢
    exact Or.inl h
theorem writtenL_substVars {P : List (Decl S)} (ρ : List (Name × Expr S)) {t : Ty S} :
    ∀ es : List (Expr S), t ∈ Expr.writtenL (Expr.substVarsL ρ es) →
      Expr.SatL P (Expr.substVarsL ρ es) →
      t ∈ Expr.writtenL es ∨ ∃ p ∈ ρ, t ∈ p.2.written ∧ p.2.Sat P
  | [], h, _ => by simp [Expr.substVarsL, Expr.writtenL] at h
  | e :: es, h, hs => by
    simp only [Expr.substVarsL, Expr.writtenL, Expr.SatL, List.mem_append] at h hs ⊢
    rcases h with h | h
    · rcases written_substVars ρ e h hs.1 with h | h
      · exact Or.inl (Or.inl h)
      · exact Or.inr h
    · rcases writtenL_substVars ρ es h hs.2 with h | h
      · exact Or.inl (Or.inr h)
      · exact Or.inr h
end

theorem writtenL_vars (θ : TSubst S) : ∀ ps : List (Param S),
    Expr.writtenL (Expr.substL θ (ps.map fun p => Expr.var p.name)) = []
  | [] => rfl
  | _ :: ps => by
    simp only [List.map, Expr.substL, Expr.subst, Expr.writtenL, Expr.written, List.nil_append]
    exact writtenL_vars θ ps

/-- A required expression of the shape of clause 2a writes no type, nor
does it after types are put for type parameters. -/
theorem shape_written {ps : List (Param S)} (θ : TSubst S) {e : Expr S} (h : ReqShape ps e) :
    (e.subst θ).written = [] := by
  unfold ReqShape at h
  split at h
  · simp [Expr.subst, Expr.written]
  · simp [Expr.subst, Expr.written]
  · obtain ⟨_, rfl⟩ := h
    simp only [Expr.subst, Expr.written]
    exact writtenL_vars θ ps
  · obtain ⟨_, rest, _, _, _, rfl⟩ := h
    simp only [Expr.subst, Expr.written, List.nil_append]
    exact writtenL_vars θ rest
  · exact h.elim

/-- What the struct-template row asks of a constraint that `Δ` names: the
arguments of a concept, and the result types of the requirements, name a
struct template only applied; a required expression writes no type. -/
def CApplied (Pf : List (Decl S)) : Constr S → Prop
  | .concept _ σs => ∀ σ ∈ σs, Applied Pf σ
  | .requires _ rs => ∀ r ∈ rs, Applied Pf r.ty ∧ r.expr.written = []

theorem capplied_subst {Pf P : List (Decl S)} (hU : Unique3 Pf) (hP : ∀ d, d ∈ P → d ∈ Pf)
    {αs : List Name} {Q : Constr S} (hQ : QOK P αs Q) {θ : TSubst S}
    (hθ : ∀ α t, θ.lookup α = some t → Applied Pf t) : CApplied Pf (Q.subst θ) := by
  cases hQ with
  | concept _ _ hσ =>
    simp only [Constr.subst, CApplied, Ty.substL_eq]
    intro σ' hσ'
    obtain ⟨σ, hσm, rfl⟩ := List.mem_map.1 hσ'
    exact applied_subst (applied_of_ok hU hP (hσ σ hσm)) hθ
  | requires _ _ hrs =>
    simp only [Constr.subst, CApplied]
    intro r' hr'
    obtain ⟨r, hrm, rfl⟩ := List.mem_map.1 hr'
    exact ⟨applied_subst (applied_of_ok hU hP (hrs r hrm).1) hθ, shape_written θ (hrs r hrm).2⟩

/-- The declarations `Pf` of a program, each ok among declarations of `Pf`. -/
def WFS (Pf : List (Decl S)) : Prop := ∀ d ∈ Pf, ∃ P', (∀ x, x ∈ P' → x ∈ Pf) ∧ DeclOK P' d

/-- The hypotheses under which an expression among declarations `P` and
under constraints `Δ` writes struct templates only applied. -/
structure Hyp (Pf P : List (Decl S)) (Δ : List (Constr S)) : Prop where
  sub : ∀ d, d ∈ P → d ∈ Pf
  uniq : Unique3 Pf
  wf : WFS Pf
  ded : ∀ d ∈ Pf, d.Deducible
  names : ∀ Q, Names P Δ Q → CApplied Pf Q

theorem names_capplied {Pf P : List (Decl S)} (hU : Unique3 Pf) (hP : ∀ d, d ∈ P → d ∈ Pf)
    (hW : WFS Pf) {Δ : List (Constr S)} (hΔ : ∀ Q ∈ Δ, CApplied Pf Q) :
    ∀ {Q : Constr S}, Names P Δ Q → CApplied Pf Q
  | _, .here hm => hΔ _ hm
  | _, .unfold hN hc hq rfl => by
    have ih := names_capplied hU hP hW hΔ hN
    simp only [CApplied] at ih
    obtain ⟨P', hP', hd⟩ := hW _ (hP _ hc)
    cases hd with
    | D_Concept _ hQs => exact capplied_subst hU hP' (hQs _ hq) (applied_mk ih)

theorem hyp_closed {Pf P : List (Decl S)} (hU : Unique3 Pf) (hP : ∀ d, d ∈ P → d ∈ Pf)
    (hW : WFS Pf) (hD : ∀ d ∈ Pf, d.Deducible) : Hyp Pf P [] :=
  ⟨hP, hU, hW, hD, fun _ hN => (names_nil' hN).elim⟩

theorem hyp_header {Pf P : List (Decl S)} (hU : Unique3 Pf) (hP : ∀ d, d ∈ P → d ∈ Pf)
    (hW : WFS Pf) (hD : ∀ d ∈ Pf, d.Deducible) {αs : List Name} {Qs : List (Constr S)}
    (hQ : ∀ Q ∈ Qs, QOK P αs Q) : Hyp Pf P Qs :=
  ⟨hP, hU, hW, hD, fun _ hN => names_capplied hU hP hW (fun Q hQm => by
    have := capplied_subst hU hP (hQ Q hQm) (θ := []) (fun _ _ h => by simp at h)
    rwa [Constr.subst_nil] at this) hN⟩

mutual
/-- The type of an expression, and each type written in it, name a struct
template only applied. -/
theorem typed_applied {Pf P : List (Decl S)} {Δ : List (Constr S)} (H : Hyp Pf P Δ)
    {Γ : Ctx S} (hΓ : ∀ x t, Γ.lookup x = some t → Applied Pf t) {e : Expr S} {τ : Ty S}
    (h : Typed P Δ Γ e τ) : Applied Pf τ ∧ (e.Sat P → ∀ t ∈ e.written, Applied Pf t) :=
  match h with
  | .T_Var hl => ⟨hΓ _ _ hl, fun _ t ht => by simp [Expr.written] at ht⟩
  | .T_Const _ => ⟨applied_atom _, fun _ t ht => by simp [Expr.written] at ht⟩
  | .T_Un _ he => ⟨applied_atom _, fun hs t ht => by
      simp only [Expr.written, Expr.Sat] at hs ht
      exact (typed_applied H hΓ he).2 hs t ht⟩
  | .T_Op _ h1 h2 => ⟨applied_atom _, fun hs t ht => by
      simp only [Expr.written, Expr.Sat, List.mem_append] at hs ht
      rcases ht with ht | ht
      · exact (typed_applied H hΓ h1).2 hs.1 t ht
      · exact (typed_applied H hΓ h2).2 hs.2 t ht⟩
  | .T_Div _ h1 h2 => ⟨applied_atom _, fun hs t ht => by
      simp only [Expr.written, Expr.Sat, List.mem_append] at hs ht
      rcases ht with ht | ht
      · exact (typed_applied H hΓ h1).2 hs.1 t ht
      · exact (typed_applied H hΓ h2).2 hs.2 t ht⟩
  | .T_Choice h0 h1 h2 => ⟨(typed_applied H hΓ h1).1, fun hs t ht => by
      simp only [Expr.written, Expr.Sat, List.mem_append] at hs ht
      rcases ht with (ht | ht) | ht
      · exact (typed_applied H hΓ h0).2 hs.1 t ht
      · exact (typed_applied H hΓ h1).2 hs.2.1 t ht
      · exact (typed_applied H hΓ h2).2 hs.2.2 t ht⟩
  | @Typed.T_Cast _ _ _ _ e τ τ' he hc => by
    have ih := typed_applied H hΓ he
    have hτ : Applied Pf τ := by
      cases hc with
      | atom _ => exact applied_atom _
      | _ => exact ih.1
    refine ⟨hτ, fun hs t ht => ?_⟩
    simp only [Expr.written, Expr.Sat, List.mem_cons] at hs ht
    rcases ht with rfl | ht
    · exact hτ
    · exact ih.2 hs t ht
  | .T_Call hm _ ha => by
    obtain ⟨P', hP', hd⟩ := H.wf _ (H.sub _ hm)
    cases hd with
    | D_Fun _ hτ _ =>
      refine ⟨applied_of_ok H.uniq hP' hτ, fun hs t ht => ?_⟩
      simp only [Expr.written, Expr.Sat] at hs ht
      obtain ⟨e, he, ht⟩ := writtenL_mem ht
      exact (targs_applied H hΓ ha).2 e he (satL_mem hs e he) t ht
  | @Typed.T_Use _ _ _ _ f ts es τ' τ αs Qs ps B σs hm hlen _ hts ha hτ' => by
    have ih := targs_applied H hΓ ha
    obtain ⟨P', hP', hd⟩ := H.wf _ (H.sub _ hm)
    have hded := H.ded _ (H.sub _ hm)
    simp only [Decl.Deducible] at hded
    cases hd with
    | D_Template _ _ _ hτ _ =>
      subst hτ'
      refine ⟨applied_subst (applied_of_ok H.uniq hP' hτ) fun α t hl => ?_, fun hs t ht => ?_⟩
      · intro hd O fs c hO hb
        obtain ⟨p, hp, ho⟩ := hded α (lookup_zip_key hl)
        refine ih.1 (p.ty.subst (TSubst.mk αs σs)) ?_ hd O fs c hO (bare_of_occurs _ O hl hb _ ho)
        rw [hts]; exact List.mem_map.2 ⟨p, hp, rfl⟩
      · simp only [Expr.written, Expr.Sat] at hs ht
        obtain ⟨e, he, ht⟩ := writtenL_mem ht
        exact ih.2 e he (satL_mem hs e he) t ht
  | .T_Req hN hr ha he => by
    have hc := H.names _ hN
    simp only [CApplied] at hc
    obtain ⟨hτ, hw⟩ := hc _ hr
    refine ⟨hτ, fun hs t ht => ?_⟩
    subst he
    rcases written_substVars _ _ ht hs with ht | ⟨p, hp, ht, hs'⟩
    · simp only at hw; rw [hw] at ht; exact nomatch ht
    · exact (targs_applied H hΓ ha).2 p.2 (List.of_mem_zip hp).2 hs' t ht
  | .T_Conv hN hr ha he => by
    have hc := H.names _ hN
    simp only [CApplied] at hc
    obtain ⟨hτ, hw⟩ := hc _ hr
    refine ⟨hτ, fun hs t ht => ?_⟩
    subst he
    simp only [Expr.written, Expr.Sat, List.mem_cons] at hs ht
    rcases ht with rfl | ht
    · exact hτ
    rcases written_substVars _ _ ht hs with ht | ⟨p, hp, ht, hs'⟩
    · simp only at hw; rw [hw] at ht; exact nomatch ht
    · exact (targs_applied H hΓ ha).2 p.2 (List.of_mem_zip hp).2 hs' t ht
  | .T_Obj he hm ha => by
    obtain ⟨P', hP', hd⟩ := H.wf _ (H.sub _ hm)
    cases hd with
    | D_Struct _ hcall =>
      cases hcall with
      | some _ hτ _ =>
        refine ⟨applied_of_ok H.uniq hP' hτ, fun hs t ht => ?_⟩
        simp only [Expr.written, Expr.Sat, List.mem_append] at hs ht
        rcases ht with ht | ht
        · exact (typed_applied H hΓ he).2 hs.1 t ht
        · obtain ⟨e, he', ht⟩ := writtenL_mem ht
          exact (targs_applied H hΓ ha).2 e he' (satL_mem hs.2 e he') t ht
  | .T_ObjUse he hm _ _ ha hτ' => by
    have ih := typed_applied H hΓ he
    obtain ⟨P', hP', hd⟩ := H.wf _ (H.sub _ hm)
    cases hd with
    | D_StructTemplate _ _ _ hcall =>
      cases hcall with
      | some _ hτ _ =>
        subst hτ'
        refine ⟨applied_subst (applied_of_ok H.uniq hP' hτ) (applied_mk (applied_app.1 ih.1)),
          fun hs t ht => ?_⟩
        simp only [Expr.written, Expr.Sat, List.mem_append] at hs ht
        rcases ht with ht | ht
        · exact ih.2 hs.1 t ht
        · obtain ⟨e, he', ht⟩ := writtenL_mem ht
          exact (targs_applied H hΓ ha).2 e he' (satL_mem hs.2 e he') t ht
  | @Typed.T_Agg _ _ _ _ O es fs c hm ha => by
    have hτ : Applied Pf (.str O) := fun _ O _ _ hO hb => by
      simp only [Ty.Bare] at hb
      subst hb
      exact nomatch (H.uniq.struct (H.sub _ hm) hO).1
    refine ⟨hτ, fun hs t ht => ?_⟩
    simp only [Expr.written, Expr.Sat, List.mem_cons] at hs ht
    rcases ht with rfl | ht
    · exact hτ
    · obtain ⟨e, he', ht⟩ := writtenL_mem ht
      exact (targs_applied H hΓ ha).2 e he' (satL_mem hs e he') t ht
  | @Typed.T_AggUse _ _ _ _ O σs es αs Qs fs c _ _ hσ _ ha => by
    have hτ : Applied Pf (.app O σs) := applied_app.2 fun σ hσm => by
      obtain ⟨_, hok⟩ := hσ σ hσm
      exact applied_of_ok H.uniq H.sub hok
    refine ⟨hτ, fun hs t ht => ?_⟩
    simp only [Expr.written, Expr.Sat, List.mem_cons] at hs ht
    rcases ht with rfl | ht
    · exact hτ
    · obtain ⟨e, he', ht⟩ := writtenL_mem ht
      exact (targs_applied H hΓ ha).2 e he' (satL_mem hs e he') t ht
  | .T_Mem he hm hf => by
    obtain ⟨P', hP', hd⟩ := H.wf _ (H.sub _ hm)
    cases hd with
    | D_Struct hfs _ =>
      refine ⟨applied_of_ok H.uniq hP' (hfs _ (fieldTy_mem hf)), fun hs t ht => ?_⟩
      simp only [Expr.written, Expr.Sat] at hs ht
      exact (typed_applied H hΓ he).2 hs t ht
  | .T_MemUse he hm _ hf hτ' => by
    have ih := typed_applied H hΓ he
    obtain ⟨P', hP', hd⟩ := H.wf _ (H.sub _ hm)
    cases hd with
    | D_StructTemplate _ _ hfs _ =>
      subst hτ'
      refine ⟨applied_subst (applied_of_ok H.uniq hP' (hfs _ (fieldTy_mem hf)))
        (applied_mk (applied_app.1 ih.1)), fun hs t ht => ?_⟩
      simp only [Expr.written, Expr.Sat] at hs ht
      exact ih.2 hs t ht
  | .T_Cid _ _ => ⟨applied_atom _, fun hs t ht => by
      simp only [Expr.written, Expr.Sat] at hs ht
      exact applied_of_ok H.uniq H.sub (hs.1 t ht)⟩
termination_by structural h
theorem targs_applied {Pf P : List (Decl S)} {Δ : List (Constr S)} (H : Hyp Pf P Δ)
    {Γ : Ctx S} (hΓ : ∀ x t, Γ.lookup x = some t → Applied Pf t) {es : List (Expr S)}
    {ts : List (Ty S)} (h : TArgs P Δ Γ es ts) :
    (∀ t ∈ ts, Applied Pf t) ∧ (∀ e ∈ es, e.Sat P → ∀ t ∈ e.written, Applied Pf t) :=
  match h with
  | .nil => ⟨fun _ h => (nomatch h), fun _ h => (nomatch h)⟩
  | .cons he hs =>
    have ih := typed_applied H hΓ he
    have ihs := targs_applied H hΓ hs
    ⟨fun t ht => by
      rcases List.mem_cons.1 ht with rfl | ht
      · exact ih.1
      · exact ihs.1 t ht,
     fun e he' => by
      rcases List.mem_cons.1 he' with rfl | he'
      · exact ih.2
      · exact ihs.2 e he'⟩
termination_by structural h
end

/-- Each type written in a body names a struct template only applied. -/
theorem body_applied {Pf P : List (Decl S)} {Δ : List (Constr S)} (H : Hyp Pf P Δ)
    {Γ : Ctx S} {B : Body S} {τ : Ty S} (h : TBody P Δ Γ B τ) :
    (∀ x t, Γ.lookup x = some t → Applied Pf t) → B.Sat P → ∀ t ∈ B.written, Applied Pf t := by
  induction h with
  | T_Decl he _ ih =>
    intro hΓ hs t ht
    have ihe := typed_applied H hΓ he
    simp only [Body.written, Body.Sat, List.mem_cons, List.mem_append, or_assoc] at hs ht
    rcases ht with rfl | ht | ht
    · exact ihe.1
    · exact ihe.2 hs.1 t ht
    · refine ih (fun x t' hx => ?_) hs.2 t ht
      rw [lookup_cons] at hx
      split at hx
      · injection hx with hx; subst hx; exact ihe.1
      · exact hΓ x t' hx
  | T_Return he =>
    intro hΓ hs t ht
    simp only [Body.written, Body.Sat] at hs ht
    exact (typed_applied H hΓ he).2 hs t ht
  | T_Branch h0 h1 h2 =>
    intro hΓ hs t ht
    simp only [Body.written, Body.Sat, List.mem_append] at hs ht
    rcases ht with (ht | ht) | ht
    · exact (typed_applied H hΓ h0).2 hs.1 t ht
    · exact (typed_applied H hΓ h1).2 hs.2.1 t ht
    · exact (typed_applied H hΓ h2).2 hs.2.2 t ht
  | @T_Loop Γ i n x s τ _ _ hs =>
    intro hΓ hsat t ht
    have hΓ' : ∀ x t, List.lookup x ((i, Ty.atom S.size) :: Γ) = some t → Applied Pf t := by
      intro x t' hx
      rw [lookup_cons] at hx
      split at hx
      · injection hx with hx; subst hx; exact applied_atom _
      · exact hΓ x t' hx
    simp only [Body.written, Body.Sat] at hsat ht
    cases hs with
    | T_Assign he =>
      simp only [Step.written, Step.Sat] at hsat ht
      exact (typed_applied H hΓ' he).2 hsat t ht
    | T_StepIf h0 h1 h2 =>
      simp only [Step.written, Step.Sat, List.mem_append] at hsat ht
      rcases ht with (ht | ht) | ht
      · exact (typed_applied H hΓ' h0).2 hsat.1 t ht
      · exact (typed_applied H hΓ' h1).2 hsat.2.1 t ht
      · exact (typed_applied H hΓ' h2).2 hsat.2.2 t ht

theorem ctx_applied {Pf : List (Decl S)} {ps : List (Param S)}
    (h : ∀ p ∈ ps, Applied Pf p.ty) : ∀ x t, (ctx ps).lookup x = some t → Applied Pf t := by
  intro x t hx
  obtain ⟨p, hp, he⟩ := List.mem_map.1 (lookup_mem_name hx)
  injection he with _ he
  exact he ▸ h p hp

theorem ctx_fields_applied {Pf : List (Decl S)} {ps : List (Param S)} {fs : List (Ty S × Name)}
    (hp : ∀ p ∈ ps, Applied Pf p.ty) (hf : ∀ f ∈ fs, Applied Pf f.1) :
    ∀ x t, (ctx ps ++ fieldCtx fs).lookup x = some t → Applied Pf t := by
  intro x t hx
  rcases List.mem_append.1 (lookup_mem_name hx) with hm | hm
  · obtain ⟨p, hp', he⟩ := List.mem_map.1 hm
    injection he with _ he
    exact he ▸ hp p hp'
  · obtain ⟨f, hf', he⟩ := List.mem_map.1 hm
    injection he with _ he
    exact he ▸ hf f hf'

theorem qok_written {Pf P : List (Decl S)} (hU : Unique3 Pf) (hP : ∀ d, d ∈ P → d ∈ Pf)
    {αs : List Name} {Q : Constr S} (hQ : QOK P αs Q) : ∀ t ∈ Q.written, Applied Pf t := by
  cases hQ with
  | concept _ _ hσ => exact fun t ht => applied_of_ok hU hP (hσ t ht)
  | requires _ hps hrs =>
    intro t ht
    simp only [Constr.written, List.mem_append, List.mem_flatMap, List.mem_cons] at ht
    rcases ht with ht | ⟨r, hr, rfl | ht⟩
    · obtain ⟨p, hp, rfl⟩ := List.mem_map.1 ht
      exact applied_of_ok hU hP (hps p hp)
    · exact applied_of_ok hU hP (hrs r hr).1
    · have := shape_written (θ := []) (hrs r hr).2
      rw [Expr.subst_nil] at this
      rw [this] at ht; exact nomatch ht

theorem header_written {Pf P : List (Decl S)} (hU : Unique3 Pf) (hP : ∀ d, d ∈ P → d ∈ Pf)
    {αs : List Name} {Qs : List (Constr S)} (hQ : ∀ Q ∈ Qs, QOK P αs Q) :
    ∀ t ∈ Header.written ⟨αs, Qs⟩, Applied Pf t := by
  intro t ht
  simp only [Header.written, List.mem_flatMap] at ht
  obtain ⟨Q, hQm, ht⟩ := ht
  exact qok_written hU hP (hQ Q hQm) t ht

/-- Each type written in a declaration names a struct template only
applied. -/
theorem decl_applied {Pf P : List (Decl S)} (hU : Unique3 Pf) (hP : ∀ d, d ∈ P → d ∈ Pf)
    (hW : WFS Pf) (hD : ∀ d ∈ Pf, d.Deducible) {d : Decl S} (hd : DeclOK P d)
    (hs : d.Sat P) : ∀ t ∈ d.written, Applied Pf t := by
  have ok := fun {αs : List Name} {τ : Ty S} (h : TyOK P αs τ) => applied_of_ok hU hP h
  cases hd with
  | D_Concept _ hQ =>
    intro t ht
    simp only [Decl.written, List.mem_flatMap] at ht
    obtain ⟨Q, hQm, ht⟩ := ht
    exact qok_written hU hP (hQ Q hQm) t ht
  | D_Fun hps hτ hB =>
    intro t ht
    simp only [Decl.Sat] at hs
    simp only [Decl.written, Option.map, Option.getD, List.nil_append, List.mem_cons,
      List.mem_append, or_assoc] at ht
    rcases ht with rfl | ht | ht
    · exact ok hτ
    · obtain ⟨p, hp, rfl⟩ := List.mem_map.1 ht; exact ok (hps p hp)
    · exact body_applied (hyp_closed hU hP hW hD) hB (ctx_applied fun p hp => ok (hps p hp)) hs t ht
  | D_Template _ hQ hps hτ hB =>
    intro t ht
    simp only [Decl.Sat] at hs
    simp only [Decl.written, Option.map, Option.getD, List.mem_cons, List.mem_append,
      or_assoc] at ht
    rcases ht with ht | rfl | ht | ht
    · exact header_written hU hP hQ t ht
    · exact ok hτ
    · obtain ⟨p, hp, rfl⟩ := List.mem_map.1 ht; exact ok (hps p hp)
    · exact body_applied (hyp_header hU hP hW hD hQ) hB (ctx_applied fun p hp => ok (hps p hp))
        hs t ht
  | D_Struct hfs hcall =>
    intro t ht
    cases hcall with
    | none =>
      simp only [Decl.written, Option.map, Option.getD, List.nil_append, List.append_nil] at ht
      obtain ⟨f, hf, rfl⟩ := List.mem_map.1 ht; exact ok (hfs f hf)
    | some hps hτ hB =>
      simp only [Decl.Sat] at hs
      simp only [Decl.written, CallOp.sig, Option.map, Option.getD, List.nil_append,
        List.mem_append, List.mem_cons, or_assoc] at ht
      rcases ht with ht | rfl | ht | ht
      · obtain ⟨f, hf, rfl⟩ := List.mem_map.1 ht; exact ok (hfs f hf)
      · exact ok hτ
      · obtain ⟨p, hp, rfl⟩ := List.mem_map.1 ht; exact ok (hps p hp)
      · exact body_applied (hyp_closed hU hP hW hD) hB
          (ctx_fields_applied (fun p hp => ok (hps p hp)) (fun f hf => ok (hfs f hf))) hs t ht
  | D_StructTemplate _ hQ hfs hcall =>
    intro t ht
    cases hcall with
    | none =>
      simp only [Decl.written, Option.map, Option.getD, List.append_nil, List.mem_append] at ht
      rcases ht with ht | ht
      · exact header_written hU hP hQ t ht
      · obtain ⟨f, hf, rfl⟩ := List.mem_map.1 ht; exact ok (hfs f hf)
    | some hps hτ hB =>
      simp only [Decl.Sat] at hs
      simp only [Decl.written, CallOp.sig, Option.map, Option.getD,
        List.mem_append, List.mem_cons, or_assoc] at ht
      rcases ht with ht | ht | rfl | ht | ht
      · exact header_written hU hP hQ t ht
      · obtain ⟨f, hf, rfl⟩ := List.mem_map.1 ht; exact ok (hfs f hf)
      · exact ok hτ
      · obtain ⟨p, hp, rfl⟩ := List.mem_map.1 ht; exact ok (hps p hp)
      · exact body_applied (hyp_header hU hP hW hD hQ) hB
          (ctx_fields_applied (fun p hp => ok (hps p hp)) (fun f hf => ok (hfs f hf))) hs t ht

theorem items_applied {Pf : List (Decl S)} (hU : Unique3 Pf) (hW : WFS Pf)
    (hD : ∀ d ∈ Pf, d.Deducible) : ∀ (is : List (Item S)) (pre : List (Decl S)),
    ItemsOK pre is → ItemsSat pre is → (∀ d, d ∈ pre → d ∈ Pf) → (∀ d ∈ Item.decls is, d ∈ Pf) →
    ∀ t ∈ is.flatMap Item.written, Applied Pf t
  | [], _, _, _, _, _, _, h => nomatch h
  | .decl d :: is, pre, hok, hs, hP, hds, t, ht => by
    have hd : d ∈ Pf := hds d (List.Mem.head _)
    simp only [List.flatMap_cons, List.mem_append, Item.written] at ht
    rcases ht with ht | ht
    · exact decl_applied hU hP hW hD hok.1 hs.1 t ht
    · refine items_applied hU hW hD is (pre ++ [d]) hok.2 hs.2 (fun x hx => ?_)
        (fun x hx => hds x (List.Mem.tail _ hx)) t ht
      rcases List.mem_append.1 hx with hx | hx
      · exact hP x hx
      · simp at hx; exact hx ▸ hd
  | .test e :: is, pre, hok, hs, hP, hds, t, ht => by
    simp only [List.flatMap_cons, List.mem_append, Item.written] at ht
    rcases ht with ht | ht
    · exact (typed_applied (hyp_closed hU hP hW hD) (fun _ _ h => by simp at h) hok.1).2 hs.1 t ht
    · exact items_applied hU hW hD is pre hok.2 hs.2 hP hds t ht

end StructRow

/-- **The struct-template row is a theorem**: in a program that meets the
other conditions, "a struct template is always written with its type
arguments", no type written in the program names a struct template unapplied
(`Program.StructRow`): the types of parameters, results, fields and
requirements, the arguments of a concept-id, the declared type of a local,
the type of an aggregate, the target of a cast. -/
theorem Program.admitted.written_applied {p : Program S} {R : Ranking p.decls}
    (H : p.admitted R) : p.StructRow := by
  have hok := items_decls p.items [] H.ok
  have hW : StructRow.WFS p.decls := fun d hd => by
    obtain ⟨P, hP, hdP⟩ := declsOK_mem _ [] hok d hd
    exact ⟨P, fun x hx => by simpa [Program.decls] using hP x hx, hdP⟩
  intro h O fs c hm τ hτ
  exact StructRow.items_applied H.unique hW H.deducible p.items [] H.ok H.sat
    (fun _ h => nomatch h) (fun _ h => h) τ hτ h O fs c hm


theorem wf_func {Pf : List (Decl S)} (hW : WF Pf) {τ : Ty S} {f : Name} {ps : List (Param S)}
    {B : Body S} (h : Decl.func none τ f ps B ∈ Pf) :
    ∃ P', (∀ p ∈ ps, TyOK P' [] p.ty) ∧ TyOK P' [] τ := by
  obtain ⟨P', hd⟩ := hW _ h
  cases hd with
  | D_Fun hps hτ _ => exact ⟨P', hps, hτ⟩

theorem wf_template {Pf : List (Decl S)} (hW : WF Pf) {hd : Header S} {τ : Ty S} {f : Name}
    {ps : List (Param S)} {B : Body S} (h : Decl.func (some hd) τ f ps B ∈ Pf) :
    ∃ P', (∀ Q ∈ hd.reqs, QOK P' hd.params Q) ∧ (∀ p ∈ ps, TyOK P' hd.params p.ty) ∧
      TyOK P' hd.params τ := by
  obtain ⟨P', d⟩ := hW _ h
  cases d with
  | D_Template _ hQ hps hτ _ => exact ⟨P', hQ, hps, hτ⟩

theorem wf_struct {Pf : List (Decl S)} (hW : WF Pf) {O : Name} {fs : List (Ty S × Name)}
    {c : Option (CallOp S)} (h : Decl.struct none O fs c ∈ Pf) :
    ∃ P', (∀ f ∈ fs, TyOK P' [] f.1) ∧ ∀ τ ps B, c = some ⟨τ, ps, B⟩ →
      (∀ p ∈ ps, TyOK P' [] p.ty) ∧ TyOK P' [] τ := by
  obtain ⟨P', d⟩ := hW _ h
  cases d with
  | D_Struct hfs hcall =>
    refine ⟨P', hfs, fun τ ps B hc => ?_⟩
    subst hc
    cases hcall with
    | some hps hτ _ => exact ⟨hps, hτ⟩

theorem wf_struct_t {Pf : List (Decl S)} (hW : WF Pf) {hd : Header S} {O : Name}
    {fs : List (Ty S × Name)} {c : Option (CallOp S)} (h : Decl.struct (some hd) O fs c ∈ Pf) :
    ∃ P', (∀ Q ∈ hd.reqs, QOK P' hd.params Q) ∧ (∀ f ∈ fs, TyOK P' hd.params f.1) ∧
      ∀ τ ps B, c = some ⟨τ, ps, B⟩ → (∀ p ∈ ps, TyOK P' hd.params p.ty) ∧ TyOK P' hd.params τ := by
  obtain ⟨P', d⟩ := hW _ h
  cases d with
  | D_StructTemplate _ hQ hfs hcall =>
    refine ⟨P', hQ, hfs, fun τ ps B hc => ?_⟩
    subst hc
    cases hcall with
    | some hps hτ _ => exact ⟨hps, hτ⟩

theorem wf_concept {Pf : List (Decl S)} (hW : WF Pf) {αs : List Name} {C : Name}
    {Qs : List (Constr S)} (h : Decl.concept αs C Qs ∈ Pf) : ∃ P', ∀ Q ∈ Qs, QOK P' αs Q := by
  obtain ⟨P', d⟩ := hW _ h
  cases d with
  | D_Concept _ hQ => exact ⟨P', hQ⟩

/-! ## The meaning of a constraint -/

/-- A closed constraint holds by its meaning: a concept where its constraints
hold at its arguments; a `requires` where each required expression, at any
values of the types of its parameters, has exactly one value, which, as its
result is used (`Req.out`), is of the type it states. -/
inductive Sem (Pf : List (Decl S)) : Constr S → Prop
  | concept {C : Name} {σs : List (Ty S)} {αs : List Name} {Qs : List (Constr S)} :
      Decl.concept αs C Qs ∈ Pf → σs.length = αs.length →
      (∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs σs))) → Sem Pf (.concept C σs)
  | requires {ps : List (Param S)} {rs : List (Req S)} :
      (∀ r ∈ rs, ∀ vs, VTys Pf vs (ps.map Param.ty) → ∃ v, Eval Pf (bindParams ps vs) r.expr v ∧
        VTy Pf (r.out v) r.ty ∧ ∀ v', Eval Pf (bindParams ps vs) r.expr v' → v' = v) →
      Sem Pf (.requires ps rs)

/-- A body with exactly one value, of type `τ`, at any values of the types of
its parameters. -/
def BodyTotal (Pf : List (Decl S)) (ps : List (Param S)) (B : Body S) (τ : Ty S) : Prop :=
  ∀ vs, VTys Pf vs (ps.map Param.ty) →
    ∃ v, EBody Pf (bindParams ps vs) B v ∧ VTy Pf v τ ∧
      ∀ v', EBody Pf (bindParams ps vs) B v' → v' = v

/-- The same for a call operator, at any values of the fields too. -/
def CallTotal (Pf : List (Decl S)) (fs : List (Ty S × Name)) (ps : List (Param S)) (B : Body S)
    (τ : Ty S) : Prop :=
  ∀ ws vs, VTys Pf ws (fs.map Prod.fst) → VTys Pf vs (ps.map Param.ty) →
    ∃ v, EBody Pf (bindParams ps vs ++ bindFields fs ws) B v ∧ VTy Pf v τ ∧
      ∀ v', EBody Pf (bindParams ps vs ++ bindFields fs ws) B v' → v' = v

/-- A declaration is total: a function, a call operator; a template and a
struct template at every `σ̄` at which its constraints hold by their meaning. -/
def TotalT (Pf : List (Decl S)) : Decl S → Prop
  | .func none τ _ ps B => BodyTotal Pf ps B τ
  | .func (some h) τ _ ps B => ∀ σs, σs.length = h.params.length →
      (∀ Q ∈ h.reqs, Sem Pf (Q.subst (TSubst.mk h.params σs))) →
      BodyTotal Pf (ps.map (Param.subst (TSubst.mk h.params σs))) (B.subst (TSubst.mk h.params σs))
        (τ.subst (TSubst.mk h.params σs))
  | .struct none _ fs (some c) => CallTotal Pf fs c.params c.body c.ret
  | .struct (some h) _ fs (some c) => ∀ σs, σs.length = h.params.length →
      (∀ Q ∈ h.reqs, Sem Pf (Q.subst (TSubst.mk h.params σs))) →
      CallTotal Pf (fs.map fun f => (f.1.subst (TSubst.mk h.params σs), f.2))
        (c.params.map (Param.subst (TSubst.mk h.params σs))) (c.body.subst (TSubst.mk h.params σs))
        (c.ret.subst (TSubst.mk h.params σs))
  | _ => True

/-- The hypotheses of progress: `P` the declarations before the point, all of
them in `Pf`, each total. -/
structure Hyp (Pf P : List (Decl S)) : Prop where
  sub : ∀ d, d ∈ P → d ∈ Pf
  uniq : Unique3 Pf
  coh : Coherent Pf
  wf : WF Pf
  total : ∀ d ∈ P, TotalT Pf d

/-- Each argument has exactly one value. -/
inductive EU (Pf : List (Decl S)) (η : Env S) : List (Expr S) → List (Value S) → Prop
  | nil : EU Pf η [] []
  | cons {e : Expr S} {es : List (Expr S)} {v : Value S} {vs : List (Value S)} :
      Eval Pf η e v → (∀ v', Eval Pf η e v' → v' = v) → EU Pf η es vs → EU Pf η (e :: es) (v :: vs)

theorem EU.args {Pf : List (Decl S)} {η : Env S} :
    ∀ {es : List (Expr S)} {vs : List (Value S)}, EU Pf η es vs → EArgs Pf η es vs
  | _, _, .nil => .nil
  | _, _, .cons he _ h => .cons he h.args

theorem EU.uniq {Pf : List (Decl S)} {η : Env S} :
    ∀ {es : List (Expr S)} {vs : List (Value S)}, EU Pf η es vs →
      ∀ {vs' : List (Value S)}, EArgs Pf η es vs' → vs' = vs
  | _, _, .nil, _, h => by cases h; rfl
  | _, _, .cons _ hu h, _, h' => by
    cases h' with
    | cons he' hs' => rw [hu _ he', h.uniq hs']

theorem EU.length {Pf : List (Decl S)} {η : Env S} :
    ∀ {es : List (Expr S)} {vs : List (Value S)}, EU Pf η es vs → es.length = vs.length
  | _, _, .nil => rfl
  | _, _, .cons _ _ h => by simp [h.length]

/-! ## A required expression at its arguments -/

theorem substVarsL_cons_notin {x : Name} {e : Expr S} {ρ : List (Name × Expr S)} :
    ∀ {ys : List Name}, x ∉ ys →
      Expr.substVarsL ((x, e) :: ρ) (ys.map .var) = Expr.substVarsL ρ (ys.map .var)
  | [], _ => rfl
  | y :: ys, h => by
    have hy : y ≠ x := fun e => h (e ▸ List.mem_cons_self ..)
    simp only [List.map, Expr.substVarsL, Expr.substVars]
    rw [lookup_tl _ _ hy, substVarsL_cons_notin (fun h' => h (List.mem_cons_of_mem _ h'))]

theorem substVarsL_vars : ∀ {xs : List Name} {es : List (Expr S)}, xs.Nodup →
    xs.length = es.length → Expr.substVarsL (xs.zip es) (xs.map .var) = es
  | [], [], _, _ => rfl
  | [], _ :: _, _, h => by simp at h
  | _ :: _, [], _, h => by simp at h
  | x :: xs, e :: es, hnd, hl => by
    rw [List.nodup_cons] at hnd
    simp only [List.zip_cons_cons, List.map, Expr.substVarsL, Expr.substVars]
    rw [lookup_hd, substVarsL_cons_notin hnd.1, substVarsL_vars hnd.2 (by simpa using hl)]
    rfl

theorem env_vars_cons {Pf : List (Decl S)} {x : Name} {v : Value S} {η : Env S} :
    ∀ {ys : List Name} {ws : List (Value S)}, x ∉ ys →
      (EArgs Pf ((x, v) :: η) (ys.map .var) ws ↔ EArgs Pf η (ys.map .var) ws)
  | [], ws, _ => by
    simp only [List.map]
    constructor <;> intro h <;> cases h <;> exact .nil
  | y :: ys, ws, h => by
    have hy : y ≠ x := fun e => h (e ▸ List.mem_cons_self ..)
    have h' : x ∉ ys := fun h' => h (List.mem_cons_of_mem _ h')
    simp only [List.map]
    constructor
    · intro ha
      cases ha with
      | cons hv hs =>
        cases hv with
        | E_Var hl =>
          rw [lookup_tl _ _ hy] at hl
          exact .cons (.E_Var hl) ((env_vars_cons h').1 hs)
    · intro ha
      cases ha with
      | cons hv hs =>
        cases hv with
        | E_Var hl =>
          refine .cons (.E_Var ?_) ((env_vars_cons h').2 hs)
          rw [lookup_tl _ _ hy]; exact hl

theorem env_vars {Pf : List (Decl S)} : ∀ {xs : List Name} {vs : List (Value S)}, xs.Nodup →
    xs.length = vs.length → EArgs Pf (xs.zip vs) (xs.map .var) vs
  | [], [], _, _ => .nil
  | [], _ :: _, _, h => by simp at h
  | _ :: _, [], _, h => by simp at h
  | x :: xs, v :: vs, hnd, hl => by
    rw [List.nodup_cons] at hnd
    simp only [List.zip_cons_cons, List.map]
    refine .cons (.E_Var (by rw [lookup_hd])) ?_
    exact (env_vars_cons hnd.1).2 (env_vars hnd.2 (by simpa using hl))

theorem env_vars_uniq {Pf : List (Decl S)} : ∀ {xs : List Name} {vs ws : List (Value S)},
    xs.Nodup → EArgs Pf (xs.zip vs) (xs.map .var) ws → xs.length = vs.length → ws = vs
  | [], [], _, _, h, _ => by cases h; rfl
  | [], _ :: _, _, _, _, h => by simp at h
  | _ :: _, [], _, _, _, h => by simp at h
  | x :: xs, v :: vs, _, hnd, ha, hl => by
    rw [List.nodup_cons] at hnd
    simp only [List.zip_cons_cons, List.map] at ha
    cases ha with
    | cons hv hs =>
      cases hv with
      | E_Var hx =>
        rw [lookup_hd] at hx
        rw [← Option.some.inj hx, env_vars_uniq hnd.2 ((env_vars_cons hnd.1).1 hs) (by simpa using hl)]

theorem vars_eq (ps : List (Param S)) :
    ps.map (fun p => (Expr.var p.name : Expr S)) = (ps.map Param.name).map .var := by
  rw [List.map_map]; rfl

theorem length_one {α : Type} {l : List α} (h : l.length = 1) : ∃ a, l = [a] := by
  match l, h with
  | [a], _ => exact ⟨a, rfl⟩

theorem length_two {α : Type} {l : List α} (h : l.length = 2) : ∃ a b, l = [a, b] := by
  match l, h with
  | [a, b], _ => exact ⟨a, b, rfl⟩

/-- The guards of the arguments of a required expression are those of the
expression they are put in: each argument occurs once. -/
theorem req_guard {ps : List (Param S)} {r : Expr S} {es : List (Expr S)} {G : List (Expr S)}
    (hrs : ReqShape ps r) (hnd : (ps.map Param.name).Nodup) (hlen : es.length = ps.length)
    (hg : (r.substVars ((ps.map Param.name).zip es)).Guarded G) : Expr.GuardedL G es := by
  have hl : (ps.map Param.name).length = es.length := by simp [hlen]
  unfold ReqShape at hrs
  split at hrs
  · rw [hrs] at hl hg
    obtain ⟨e, rfl⟩ := length_one hl.symm
    simp only [List.zip_cons_cons, List.zip_nil_right, Expr.substVars, Expr.Guarded] at hg
    rw [lookup_hd] at hg
    exact ⟨hg, trivial⟩
  · rename_i a b
    rw [hrs] at hl hg hnd
    have hab : b ≠ a := fun e => by simp [e] at hnd
    obtain ⟨e₁, e₂, rfl⟩ := length_two hl.symm
    simp only [List.zip_cons_cons, List.zip_nil_right, Expr.substVars, Expr.Guarded] at hg
    rw [lookup_hd, lookup_tl _ _ hab, lookup_hd] at hg
    exact ⟨hg.1, hg.2, trivial⟩
  · obtain ⟨rfl, rfl⟩ := hrs
    simp only [Expr.substVars, Expr.Guarded] at hg
    rwa [vars_eq, substVarsL_vars hnd hl] at hg
  · obtain ⟨p, rest, rfl, rfl, _, rfl⟩ := hrs
    obtain ⟨e₁, es', rfl⟩ : ∃ e₁ es', es = e₁ :: es' := by
      cases es with
      | nil => simp at hlen
      | cons e₁ es' => exact ⟨e₁, es', rfl⟩
    rw [List.map_cons, List.nodup_cons] at hnd
    simp only [List.map_cons, List.zip_cons_cons, Expr.substVars, Expr.Guarded] at hg
    rw [lookup_hd, vars_eq, substVarsL_cons_notin hnd.1,
      substVarsL_vars hnd.2 (by simpa using hl)] at hg
    exact hg
  · exact hrs.elim


/-- A required expression at the values of its parameters, and at
expressions that have exactly those values: one value, the same. -/
theorem req_eval0 {Pf : List (Decl S)} {η : Env S} {ps : List (Param S)} {r : Expr S}
    {es : List (Expr S)} {vs : List (Value S)} (hrs : ReqShape ps r)
    (hnd : (ps.map Param.name).Nodup) (hE : EU Pf η es vs) (hlen : es.length = ps.length)
    {v : Value S} :
    Eval Pf (bindParams ps vs) r v ↔ Eval Pf η (r.substVars ((ps.map Param.name).zip es)) v := by
  have hl : (ps.map Param.name).length = es.length := by simp [hlen]
  have hvl : (ps.map Param.name).length = vs.length := hl.trans hE.length
  unfold bindParams
  unfold ReqShape at hrs
  split at hrs
  · rw [hrs] at hl hvl ⊢
    obtain ⟨e, rfl⟩ := length_one hl.symm
    obtain ⟨w, rfl⟩ := length_one hvl.symm
    cases hE with
    | cons he hu _ =>
    simp only [List.zip_cons_cons, List.zip_nil_right, Expr.substVars]
    rw [lookup_hd]
    simp only [Option.getD_some]
    constructor
    · intro h
      cases h with
      | E_Un h1 hw =>
        cases h1 with
        | E_Var hx =>
          rw [lookup_hd] at hx; cases hx
          exact .E_Un he hw
    · intro h
      cases h with
      | E_Un h1 hw =>
        have := hu _ h1; subst this
        exact .E_Un (.E_Var (lookup_hd _ _ _)) hw
  · rename_i a b
    rw [hrs] at hl hvl hnd ⊢
    have hab : b ≠ a := fun e => by simp [e] at hnd
    obtain ⟨e₁, e₂, rfl⟩ := length_two hl.symm
    obtain ⟨w₁, w₂, rfl⟩ := length_two hvl.symm
    cases hE with
    | cons he₁ hu₁ hE =>
    cases hE with
    | cons he₂ hu₂ _ =>
    simp only [List.zip_cons_cons, List.zip_nil_right, Expr.substVars]
    rw [lookup_hd, lookup_tl _ _ hab, lookup_hd]
    simp only [Option.getD_some]
    constructor
    · intro h
      cases h with
      | E_Op h1 h2 hv =>
        cases h1 with
        | E_Var hx =>
        cases h2 with
        | E_Var hy =>
          rw [lookup_hd] at hx; cases hx
          rw [lookup_tl _ _ hab, lookup_hd] at hy; cases hy
          exact .E_Op he₁ he₂ hv
    · intro h
      cases h with
      | E_Op h1 h2 hv =>
        have := hu₁ _ h1; subst this
        have := hu₂ _ h2; subst this
        refine .E_Op (.E_Var (lookup_hd _ _ _)) (.E_Var ?_) hv
        rw [lookup_tl _ _ hab, lookup_hd]
  · obtain ⟨rfl, rfl⟩ := hrs
    simp only [Expr.substVars]
    rw [vars_eq, substVarsL_vars hnd hl]
    constructor
    · intro h
      cases h with
      | E_Call hm hts ha hb =>
        obtain rfl := env_vars_uniq hnd ha hvl
        exact .E_Call hm hts hE.args hb
      | E_Use hm hi hts ha hb =>
        obtain rfl := env_vars_uniq hnd ha hvl
        exact .E_Use hm hi hts hE.args hb
    · intro h
      cases h with
      | E_Call hm hts ha hb =>
        obtain rfl := hE.uniq ha
        exact .E_Call hm hts (env_vars hnd hvl) hb
      | E_Use hm hi hts ha hb =>
        obtain rfl := hE.uniq ha
        exact .E_Use hm hi hts (env_vars hnd hvl) hb
  · obtain ⟨p, rest, rfl, rfl, _, rfl⟩ := hrs
    cases hE with
    | nil => simp at hlen
    | cons he hu hE =>
    rw [List.map_cons, List.nodup_cons] at hnd
    simp only [List.map_cons, List.length_cons, Nat.add_right_cancel_iff] at hl hvl
    have hl' := hl
    have hvl' := hvl
    simp only [List.map_cons, List.zip_cons_cons, Expr.substVars]
    rw [lookup_hd, vars_eq, substVarsL_cons_notin hnd.1, substVarsL_vars hnd.2 hl']
    simp only [Option.getD_some]
    constructor
    · intro h
      cases h with
      | E_Obj h0 hm ha hb =>
        cases h0 with
        | E_Var hx =>
          rw [lookup_hd] at hx; cases hx
          obtain rfl := env_vars_uniq hnd.2 ((env_vars_cons hnd.1).1 ha) hvl'
          exact .E_Obj he hm hE.args hb
      | E_ObjUse h0 hm hi ha hb =>
        cases h0 with
        | E_Var hx =>
          rw [lookup_hd] at hx; cases hx
          obtain rfl := env_vars_uniq hnd.2 ((env_vars_cons hnd.1).1 ha) hvl'
          exact .E_ObjUse he hm hi hE.args hb
    · intro h
      cases h with
      | E_Obj h0 hm ha hb =>
        have := hu _ h0; subst this
        obtain rfl := hE.uniq ha
        exact .E_Obj (.E_Var (lookup_hd _ _ _)) hm ((env_vars_cons hnd.1).2 (env_vars hnd.2 hvl')) hb
      | E_ObjUse h0 hm hi ha hb =>
        have := hu _ h0; subst this
        obtain rfl := hE.uniq ha
        exact .E_ObjUse (.E_Var (lookup_hd _ _ _)) hm hi
          ((env_vars_cons hnd.1).2 (env_vars hnd.2 hvl')) hb
  · exact hrs.elim

/-- The same, with types put for the type parameters. -/
theorem req_eval {Pf : List (Decl S)} {η : Env S} {θ : TSubst S} {ps : List (Param S)}
    {r : Expr S} {es : List (Expr S)} {vs : List (Value S)} (hrs : ReqShape ps r)
    (hnd : (ps.map Param.name).Nodup) (hlen : es.length = ps.length)
    (hE : EU Pf η (es.map (Expr.subst θ)) vs) {v : Value S} :
    Eval Pf (bindParams (ps.map (Param.subst θ)) vs) (r.subst θ) v ↔
      Eval Pf η ((r.substVars ((ps.map Param.name).zip es)).subst θ) v := by
  rw [Expr.subst_substVars, ← zip_map_right']
  have h := req_eval0 (v := v) (hrs.subst θ) (by rw [names_subst]; exact hnd) hE (by simp [hlen])
  rw [names_subst] at h
  exact h

/-- At a call, the value of the definition the typing found is the only one:
another definition that applies gives the same, by clause 2b. -/
theorem call_unique {Pf : List (Decl S)} (hC : Coherent Pf) {η : Env S} {f : Name}
    {ts : List (Ty S)} {es : List (Expr S)} {vs : List (Value S)} {ps : List (Param S)}
    {B : Body S} {v : Value S} (hpick : Picks Pf f ts ps B) (hE : EU Pf η es vs)
    (hvs : VTys Pf vs ts) (hb : EBody Pf (bindParams ps vs) B v)
    (hu : ∀ v', EBody Pf (bindParams ps vs) B v' → v' = v) :
    ∀ v', Eval Pf η (.call f ts es) v' → v' = v := by
  intro v' h
  have key : ∀ ps' B' vs', Picks Pf f ts ps' B' → EArgs Pf η es vs' →
      EBody Pf (bindParams ps' vs') B' v' → v' = v := by
    intro ps' B' vs' hp ha hb'
    obtain rfl := hE.uniq ha
    by_cases e : (ps', B') = (ps, B)
    · injection e with e1 e2; subst e1 e2; exact hu _ hb'
    · exact (hC hpick hp (Ne.symm e) hvs hb hb').symm
  cases h with
  | E_Call hm hts ha hb' => exact key _ _ _ (.inl ⟨_, hm, hts⟩) ha hb'
  | E_Use hm hi hts ha hb' => exact key _ _ _ (.inr ⟨_, _, _, _, _, _, hm, hi, hts⟩) ha hb'

theorem names_shaped {Pf P : List (Decl S)} (hsub : ∀ d, d ∈ P → d ∈ Pf) (hW : WF Pf)
    {Δ : List (Constr S)} (hΔs : ∀ Q ∈ Δ, Q.Shaped) :
    ∀ {Q : Constr S}, Names P Δ Q → Q.Shaped
  | _, .here hm => hΔs _ hm
  | _, .unfold _ hc hq rfl => by
    obtain ⟨_, hQ⟩ := wf_concept hW (hsub _ hc)
    exact (hQ _ hq).shaped.subst _

/-- What `Δ` names holds by its meaning where `Δ` does. -/
theorem names_sem {Pf P : List (Decl S)} (hsub : ∀ d, d ∈ P → d ∈ Pf) (hU : Unique3 Pf)
    (hW : WF Pf) {Δ : List (Constr S)} {θ : TSubst S} (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) :
    ∀ {Q : Constr S}, Names P Δ Q → Sem Pf (Q.subst θ)
  | _, .here hm => hΔ _ hm
  | _, .unfold hN hc hq rfl => by
    have ih := names_sem hsub hU hW hΔ hN
    simp only [Constr.subst] at ih
    cases ih with
    | concept hc' hlen hall =>
      obtain ⟨rfl, rfl⟩ := hU.concept hc' (hsub _ hc)
      obtain ⟨_, hQ⟩ := wf_concept hW (hsub _ hc)
      have hl := hlen
      simp only [Ty.substL_eq, List.length_map] at hl
      rw [Constr.subst_comp θ hl (hQ _ hq)]
      have := hall _ hq
      rwa [Ty.substL_eq] at this

/-! ## Guards -/

/-- The divisors in `G` are safe: each has a value at which the test of it
against zero said "not zero". -/
def GOK3 (Pf : List (Decl S)) (θ : TSubst S) (η : Env S) (G : List (Expr S)) : Prop :=
  ∀ d ∈ G, ∃ (t : S.BSym) (z y : S.V) (g : Bool), S.zeroTest t z = some g ∧
    Eval Pf η (d.subst θ) (.atom y) ∧ S.binFn t y z = (if g then S.ff else S.tt)

theorem gok3_nil (Pf : List (Decl S)) (θ : TSubst S) (η : Env S) : GOK3 Pf θ η [] :=
  fun _ h => nomatch h

theorem gok3_test {Pf : List (Decl S)} {θ : TSubst S} {η : Env S} {o : S.BSym} {d : Expr S}
    {z : S.V} {g : Bool} (hz : S.zeroTest o z = some g)
    (hev : Eval Pf η ((Expr.bin o d (.const z)).subst θ) (.atom (if g then S.ff else S.tt))) :
    ∃ (t : S.BSym) (z y : S.V) (g : Bool), S.zeroTest t z = some g ∧
      Eval Pf η (d.subst θ) (.atom y) ∧ S.binFn t y z = (if g then S.ff else S.tt) := by
  simp only [Expr.subst] at hev
  cases hev with
  | E_Op hd hz' hv =>
    cases hz'
    exact ⟨o, z, _, g, hz, hd, hv.symm⟩

theorem gok3_then {Pf : List (Decl S)} {θ : TSubst S} {η : Env S} {G : List (Expr S)}
    {c : Expr S} (hev : Eval Pf η (c.subst θ) (.atom S.tt)) (hG : GOK3 Pf θ η G) :
    GOK3 Pf θ η ((guards c).1 ++ G) := by
  intro d hd
  rcases List.mem_append.1 hd with hd | hd
  · obtain ⟨o, z, rfl, hz⟩ := guards_then hd
    exact gok3_test (g := false) hz hev
  · exact hG d hd

theorem gok3_else {Pf : List (Decl S)} {θ : TSubst S} {η : Env S} {G : List (Expr S)}
    {c : Expr S} (hev : Eval Pf η (c.subst θ) (.atom S.ff)) (hG : GOK3 Pf θ η G) :
    GOK3 Pf θ η ((guards c).2 ++ G) := by
  intro d hd
  rcases List.mem_append.1 hd with hd | hd
  · obtain ⟨o, z, rfl, hz⟩ := guards_else hd
    exact gok3_test (g := true) hz hev
  · exact hG d hd


theorem targs_comp {P : List (Decl S)} {αs : List Name} {σs : List (Ty S)} (θ : TSubst S)
    (hl : σs.length = αs.length) {ps : List (Param S)} (hps : ∀ p ∈ ps, TyOK P αs p.ty) :
    Ty.substL θ (ps.map fun p => p.ty.subst (TSubst.mk αs σs)) =
      (ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst θ))))).map Param.ty := by
  rw [Ty.substL_eq, List.map_map, List.map_map]
  exact List.map_congr_left (fun p hp => Ty.subst_comp θ hl (hps p hp))

theorem fields_comp {P : List (Decl S)} {αs : List Name} {σs : List (Ty S)} (θ : TSubst S)
    (hl : σs.length = αs.length) {fs : List (Ty S × Name)} (hfs : ∀ f ∈ fs, TyOK P αs f.1) :
    Ty.substL θ (fs.map fun f => f.1.subst (TSubst.mk αs σs)) =
      (fs.map fun f => (f.1.subst (TSubst.mk αs (σs.map (Ty.subst θ))), f.2)).map Prod.fst := by
  rw [Ty.substL_eq, List.map_map, List.map_map]
  exact List.map_congr_left (fun f hf => Ty.subst_comp θ hl (hfs f hf))

/-! ## Progress with preservation and uniqueness

By mutual induction over the static derivation of a template's body (or of a
function's, with no substitution), in the declarations before it, at a
substitution `θ` under which its constraints `Δ` hold by their meaning.  A
use of a template typed in the body is total by the induction over the
declarations (`Hyp.total`), at the types `σ̄θ`; that its constraints hold by
their meaning there comes from their entailment, by the same induction
(`sem_ent`); a required expression is resolved by the meaning of the
constraint that names it (`names_sem`, `req_eval`). -/

mutual
theorem prog3_e {Pf P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} (h : Typed P Δ Γ e τ) :
    ∀ {η : Env S} {G : List (Expr S)}, Agree Pf η (Γ.substC θ) → e.Guarded G → GOK3 Pf θ η G →
      ∃ v, Eval Pf η (e.subst θ) v ∧ VTy Pf v (τ.subst θ) ∧
        ∀ v', Eval Pf η (e.subst θ) v' → v' = v :=
  match h with
  | .T_Var hl => fun hA _ _ => by
    obtain ⟨v, hv, hvt⟩ := hA _ _ (lookup_substC hl)
    simp only [Expr.subst]
    refine ⟨v, .E_Var hv, hvt, fun v' h' => ?_⟩
    cases h' with
    | E_Var hl' => rw [hv] at hl'; exact (Option.some.inj hl').symm
  | .T_Const hc => fun _ _ _ => by
    simp only [Expr.subst, Ty.subst]
    exact ⟨_, .E_Const, .atom hc, fun v' h' => by cases h'; rfl⟩
  | .T_Un hu he => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨v, hv, hvt, hvu⟩ := prog3_e H hΔ hΔs he hA hg hG
    simp only [Ty.subst] at hvt
    obtain ⟨c, rfl, hc⟩ := vty_atom hvt
    simp only [Expr.subst, Ty.subst]
    refine ⟨_, .E_Un hv rfl, .atom (S.unTy_ok _ _ _ (hc ▸ hu)), fun v' h' => ?_⟩
    cases h' with
    | E_Un h1 hw =>
      have e := hvu _ h1; injection e with e; subst e hw; rfl
  | .T_Op hb h₁ h₂ => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨v₁, hv₁, hvt₁, hu₁⟩ := prog3_e H hΔ hΔs h₁ hA hg.1 hG
    obtain ⟨v₂, hv₂, hvt₂, hu₂⟩ := prog3_e H hΔ hΔs h₂ hA hg.2 hG
    simp only [Ty.subst] at hvt₁ hvt₂
    obtain ⟨c₁, rfl, hc₁⟩ := vty_atom hvt₁
    obtain ⟨c₂, rfl, hc₂⟩ := vty_atom hvt₂
    simp only [Expr.subst, Ty.subst]
    refine ⟨_, .E_Op hv₁ hv₂ rfl, .atom (S.binTy_ok _ _ _ _ (hc₁ ▸ hc₂ ▸ hb)), fun v' h' => ?_⟩
    cases h' with
    | E_Op h1 h2 hv =>
      have e₁ := hu₁ _ h1; have e₂ := hu₂ _ h2
      injection e₁ with e₁; injection e₂ with e₂; subst e₁ e₂ hv; rfl
  | .T_Div hb h₁ h₂ => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨hg₁, hg₂, hdG⟩ := hg
    obtain ⟨v₁, hv₁, hvt₁, hu₁⟩ := prog3_e H hΔ hΔs h₁ hA hg₁ hG
    obtain ⟨v₂, hv₂, hvt₂, hu₂⟩ := prog3_e H hΔ hΔs h₂ hA hg₂ hG
    simp only [Ty.subst] at hvt₁ hvt₂
    obtain ⟨c₁, rfl, hc₁⟩ := vty_atom hvt₁
    obtain ⟨c₂, rfl, hc₂⟩ := vty_atom hvt₂
    obtain ⟨t, z, y, g, hz, hy, hbin⟩ := hG _ hdG
    have ey := hu₂ _ hy
    injection ey with ey
    subst ey
    have hs := S.pbin_guard _ t z g c₁ y _ hz hbin (hc₁ ▸ hc₂ ▸ hb)
    obtain ⟨r, hr⟩ := Option.isSome_iff_exists.1 hs
    simp only [Expr.subst, Ty.subst]
    refine ⟨_, .E_Div hv₁ hv₂ hr, .atom (S.pbinTy_ok _ _ _ _ _ (hc₁ ▸ hc₂ ▸ hb) hr),
      fun v' h' => ?_⟩
    cases h' with
    | E_Div h1 h2 hr' =>
      have e₁ := hu₁ _ h1; have e₂ := hu₂ _ h2
      injection e₁ with e₁; injection e₂ with e₂; subst e₁ e₂
      rw [hr] at hr'; cases hr'; rfl
  | .T_Choice h₀ h₁ h₂ => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨hg₀, hg₁, hg₂⟩ := hg
    obtain ⟨v₀, hv₀, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs h₀ hA hg₀ hG
    simp only [Ty.subst] at hvt₀
    obtain ⟨c₀, rfl, hc₀⟩ := vty_atom hvt₀
    simp only [Expr.subst]
    rcases S.bool_cases c₀ hc₀ with rfl | rfl
    · obtain ⟨v, hv, hvt, hu⟩ := prog3_e H hΔ hΔs h₁ hA hg₁ (gok3_then hv₀ hG)
      refine ⟨v, .E_True hv₀ hv, hvt, fun v' h' => ?_⟩
      cases h' with
      | E_True _ h1 => exact hu _ h1
      | E_False h0 _ =>
        have e := hu₀ _ h0; injection e with e; exact absurd e.symm S.tt_ne_ff
    · obtain ⟨v, hv, hvt, hu⟩ := prog3_e H hΔ hΔs h₂ hA hg₂ (gok3_else hv₀ hG)
      refine ⟨v, .E_False hv₀ hv, hvt, fun v' h' => ?_⟩
      cases h' with
      | E_True h0 _ =>
        have e := hu₀ _ h0; injection e with e; exact absurd e S.tt_ne_ff
      | E_False _ h2 => exact hu _ h2
  | .T_Cast he hcast => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨v, hv, hvt, hvu⟩ := prog3_e H hΔ hΔs he hA hg hG
    simp only [Expr.subst]
    refine ⟨_, .E_Cast hv rfl, vty_conv hvt (hcast.subst θ), fun v' h' => ?_⟩
    cases h' with
    | E_Cast h1 hw => rw [hw, hvu _ h1]
  | .T_Cid _ _ => fun _ _ _ => by
    simp only [Expr.subst, Ty.subst]
    exact ⟨_, .E_Cid, .atom (S.ofBool_bool _), fun v' h' => by cases h'; rfl⟩
  | @Typed.T_Call _ _ _ _ f ts es τ ps B hm hts ha => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs ha hA hg hG
    subst hts
    obtain ⟨_, hpc, hτc⟩ := wf_func H.wf (H.sub _ hm)
    have hts' : Ty.substL θ (ps.map Param.ty) = ps.map Param.ty := by
      rw [Ty.substL_eq]; exact closed_map θ hpc
    rw [hts'] at hvs
    obtain ⟨v, hb, hvt, hu⟩ := H.total _ hm vs hvs
    simp only [Expr.subst]
    rw [hts', Ty.subst_closed θ hτc]
    exact ⟨v, .E_Call (H.sub _ hm) rfl hE.args hb, hvt,
      call_unique H.coh (.inl ⟨_, H.sub _ hm, rfl⟩) hE hvs hb hu⟩
  | @Typed.T_Use _ _ _ _ f ts es τ' τ αs Qs ps B σs hm hlen hQ hts ha hτ => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs ha hA hg hG
    subst hts hτ
    obtain ⟨_, hQw, hpw, hτw⟩ := wf_template H.wf (H.sub _ hm)
    have hlen' : (σs.map (Ty.subst θ)).length = αs.length := by simpa using hlen
    rw [targs_comp θ hlen hpw] at hvs
    have hsem : ∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs (σs.map (Ty.subst θ)))) := by
      intro Q hQm
      have := sem_entall H hΔ hΔs hQ (shaped_map _ hQw) _ (List.mem_map.2 ⟨Q, hQm, rfl⟩)
      rwa [Constr.subst_comp θ hlen (hQw Q hQm)] at this
    obtain ⟨v, hb, hvt, hu⟩ := H.total _ hm (σs.map (Ty.subst θ)) hlen' hsem vs hvs
    have hi : (Decl.func (some ⟨αs, Qs⟩) τ f ps B).inst (σs.map (Ty.subst θ)) =
        some (.func none (τ.subst (TSubst.mk αs (σs.map (Ty.subst θ)))) f
          (ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst θ)))))
          (B.subst (TSubst.mk αs (σs.map (Ty.subst θ))))) := by
      simp only [Decl.inst, Decl.subst]; simp only [hlen', ↓reduceIte]
    simp only [Expr.subst]
    rw [targs_comp θ hlen hpw, Ty.subst_comp θ hlen hτw]
    exact ⟨v, .E_Use (H.sub _ hm) hi rfl hE.args hb, hvt,
      call_unique H.coh (.inr ⟨_, _, _, _, _, _, H.sub _ hm, hi, rfl⟩) hE hvs hb hu⟩
  | @Typed.T_Req _ _ _ _ _ ps rs r τ es hN hr ha he => fun hA hg hG => by
    subst he
    obtain ⟨hnd, hsh⟩ := names_shaped H.sub H.wf hΔs hN
    have hrs : ReqShape ps r := hsh _ hr
    have hlen : es.length = ps.length := by simpa using ha.length
    have hgl := req_guard hrs hnd hlen hg
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs ha hA hgl hG
    have hsem := names_sem H.sub H.uniq H.wf hΔ hN
    simp only [Constr.subst] at hsem
    cases hsem with
    | requires hreq =>
      rw [Expr.substL_eq] at hE
      rw [Ty.substL_eq, ← tys_subst] at hvs
      obtain ⟨v, hv, hvt, hu⟩ := hreq _ (List.mem_map.2 ⟨_, hr, rfl⟩) vs hvs
      exact ⟨v, (req_eval hrs hnd hlen hE).1 hv, hvt,
        fun v' h' => hu _ ((req_eval hrs hnd hlen hE).2 h')⟩
  | @Typed.T_Conv _ _ _ _ _ ps rs r τ es hN hr ha he => fun hA hg hG => by
    subst he
    simp only [Expr.Guarded] at hg
    obtain ⟨hnd, hsh⟩ := names_shaped H.sub H.wf hΔs hN
    have hrs : ReqShape ps r := hsh _ hr
    have hlen : es.length = ps.length := by simpa using ha.length
    have hgl := req_guard hrs hnd hlen hg
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs ha hA hgl hG
    have hsem := names_sem H.sub H.uniq H.wf hΔ hN
    simp only [Constr.subst] at hsem
    cases hsem with
    | requires hreq =>
      rw [Expr.substL_eq] at hE
      rw [Ty.substL_eq, ← tys_subst] at hvs
      obtain ⟨v, hv, hvt, hu⟩ := hreq _ (List.mem_map.2 ⟨_, hr, rfl⟩) vs hvs
      simp only [Expr.subst]
      refine ⟨_, .E_Cast ((req_eval hrs hnd hlen hE).1 hv) rfl, hvt, fun v' h' => ?_⟩
      cases h' with
      | E_Cast h1 hw => rw [hw, hu _ ((req_eval hrs hnd hlen hE).2 h1)]
  | @Typed.T_Obj _ _ _ _ O e es fs τ ps B he hm ha => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨v₀, hv₀, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs he hA hg.1 hG
    simp only [Ty.subst] at hvt₀
    obtain ⟨ws, fs', c', rfl, hm', hws⟩ := vty_str hvt₀
    obtain ⟨_, rfl, _⟩ := H.uniq.struct (H.sub _ hm) hm'
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs ha hA hg.2 hG
    obtain ⟨_, _, hcw⟩ := wf_struct H.wf (H.sub _ hm)
    obtain ⟨hpw, hτw⟩ := hcw _ _ _ rfl
    rw [Ty.substL_eq, closed_map θ hpw] at hvs
    obtain ⟨v, hb, hvt, hu⟩ := H.total _ hm ws vs hws hvs
    simp only [Expr.subst, Ty.subst]
    rw [Ty.subst_closed θ hτw]
    refine ⟨v, .E_Obj hv₀ (H.sub _ hm) hE.args hb, hvt, fun v' h' => ?_⟩
    cases h' with
    | E_Obj he' hm'' ha' hb' =>
      have e1 := hu₀ _ he'; injection e1 with e1; subst e1
      obtain ⟨_, rfl, hc⟩ := H.uniq.struct hm'' (H.sub _ hm)
      injection hc with hc; injection hc with hτ' hps' hB'; subst hτ' hps' hB'
      obtain rfl := hE.uniq ha'
      exact hu _ hb'
  | @Typed.T_ObjUse _ _ _ _ O σs e es αs Qs fs τ τ' ps B he hm hlen hQ ha hτ =>
    fun hA hg hG => by
    subst hτ
    simp only [Expr.Guarded] at hg
    obtain ⟨v₀, hv₀, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs he hA hg.1 hG
    simp only [Ty.subst, Ty.substL_eq] at hvt₀
    obtain ⟨ws, hd', fs', c', rfl, hm', _, hws⟩ := vty_app hvt₀
    obtain ⟨hh, rfl, rfl⟩ := H.uniq.struct (H.sub _ hm) hm'
    cases hh
    obtain ⟨_, hQw, hfw, hcw⟩ := wf_struct_t H.wf (H.sub _ hm)
    obtain ⟨hpw, hτw⟩ := hcw _ _ _ rfl
    have hlen' : (σs.map (Ty.subst θ)).length = αs.length := by simpa using hlen
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs ha hA hg.2 hG
    rw [targs_comp θ hlen hpw] at hvs
    have hsem : ∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs (σs.map (Ty.subst θ)))) := by
      intro Q hQm
      have := sem_entall H hΔ hΔs hQ (shaped_map _ hQw) _ (List.mem_map.2 ⟨Q, hQm, rfl⟩)
      rwa [Constr.subst_comp θ hlen (hQw Q hQm)] at this
    obtain ⟨v, hb, hvt, hu⟩ := H.total _ hm (σs.map (Ty.subst θ)) hlen' hsem ws vs hws hvs
    have hi : (Decl.struct (some ⟨αs, Qs⟩) O fs (some ⟨τ, ps, B⟩)).inst (σs.map (Ty.subst θ)) =
        some (.struct none O (fs.map fun f => (f.1.subst (TSubst.mk αs (σs.map (Ty.subst θ))), f.2))
          (some ⟨τ.subst (TSubst.mk αs (σs.map (Ty.subst θ))),
            ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst θ)))),
            B.subst (TSubst.mk αs (σs.map (Ty.subst θ)))⟩)) := by
      simp only [Decl.inst, Decl.subst, Option.map, CallOp.subst]; simp only [hlen', ↓reduceIte]
    simp only [Expr.subst, Ty.subst, Ty.substL_eq]
    rw [Ty.subst_comp θ hlen hτw]
    refine ⟨v, .E_ObjUse hv₀ (H.sub _ hm) hi hE.args hb, hvt, fun v' h' => ?_⟩
    cases h' with
    | E_ObjUse he' hm'' hi' ha' hb' =>
      have e1 := hu₀ _ he'; injection e1 with e1; subst e1
      obtain ⟨hh, rfl, rfl⟩ := H.uniq.struct hm'' (H.sub _ hm)
      cases hh
      rw [hi] at hi'
      simp only [Option.some.injEq, Decl.struct.injEq, CallOp.mk.injEq, true_and] at hi'
      obtain ⟨rfl, rfl, rfl, rfl⟩ := hi'
      obtain rfl := hE.uniq ha'
      exact hu _ hb'
  | @Typed.T_Agg _ _ _ _ O es fs c hm ha => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs ha hA hg hG
    obtain ⟨_, hfw, _⟩ := wf_struct H.wf (H.sub _ hm)
    rw [Ty.substL_eq, closed_fields θ hfw] at hvs
    simp only [Expr.subst, Ty.subst]
    refine ⟨_, .E_Agg hE.args, .tuple (H.sub _ hm) hvs, fun v' h' => ?_⟩
    cases h' with
    | E_Agg ha' => rw [hE.uniq ha']
  | @Typed.T_AggUse _ _ _ _ O σs es αs Qs fs c hm hlen hσ hQ ha => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs ha hA hg hG
    obtain ⟨_, _, hfw, _⟩ := wf_struct_t H.wf (H.sub _ hm)
    rw [fields_comp θ hlen hfw] at hvs
    simp only [Expr.subst, Ty.subst, Ty.substL_eq]
    refine ⟨_, .E_Agg hE.args, .tupleApp (H.sub _ hm) (by simpa using hlen) hvs, fun v' h' => ?_⟩
    cases h' with
    | E_Agg ha' => rw [hE.uniq ha']
  | @Typed.T_Mem _ _ _ _ O e y fs c τ he hm hf => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨v₀, hv₀, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs he hA hg hG
    simp only [Ty.subst] at hvt₀
    obtain ⟨vs, fs', c', rfl, hm', hvs⟩ := vty_str hvt₀
    obtain ⟨_, rfl, _⟩ := H.uniq.struct (H.sub _ hm) hm'
    obtain ⟨_, hfw, _⟩ := wf_struct H.wf (H.sub _ hm)
    obtain ⟨k, w, hk, hw, hwt⟩ := field_val hf hvs
    simp only [Expr.subst, Ty.subst]
    rw [Ty.subst_closed θ (hfw _ (fieldTy_mem hf))]
    refine ⟨w, .E_Mem hv₀ rfl (H.sub _ hm) hk hw, hwt, fun v' h' => ?_⟩
    cases h' with
    | E_Mem he' hO hm'' hk' hw' =>
      have e1 := hu₀ _ he'; injection e1 with e1; subst e1
      simp only [Ty.head, Option.some.injEq] at hO; subst hO
      obtain ⟨_, rfl, _⟩ := H.uniq.struct hm'' (H.sub _ hm)
      rw [hk] at hk'; cases hk'
      rw [hw] at hw'; exact (Option.some.inj hw').symm
  | @Typed.T_MemUse _ _ _ _ O σs e y hd fs c τ τ' he hm _ hf hτ => fun hA hg hG => by
    subst hτ
    simp only [Expr.Guarded] at hg
    obtain ⟨v₀, hv₀, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs he hA hg hG
    simp only [Ty.subst, Ty.substL_eq] at hvt₀
    obtain ⟨vs, hd', fs', c', rfl, hm', hl', hvs⟩ := vty_app hvt₀
    obtain ⟨hh, rfl, _⟩ := H.uniq.struct (H.sub _ hm) hm'
    cases hh
    obtain ⟨_, _, hfw, _⟩ := wf_struct_t H.wf (H.sub _ hm)
    have hlen : σs.length = hd.params.length := by simpa using hl'
    have hf' : fieldTy (fs.map fun f => (f.1.subst (TSubst.mk hd.params (σs.map (Ty.subst θ))), f.2)) y
        = some (τ.subst (TSubst.mk hd.params (σs.map (Ty.subst θ)))) := by
      rw [fieldTy_map, hf]; rfl
    obtain ⟨k, w, hk, hw, hwt⟩ := field_val hf' hvs
    rw [fieldIdx_map] at hk
    simp only [Expr.subst]
    rw [Ty.subst_comp θ hlen (hfw _ (fieldTy_mem hf))]
    refine ⟨w, .E_Mem hv₀ rfl (H.sub _ hm) hk hw, hwt, fun v' h' => ?_⟩
    cases h' with
    | E_Mem he' hO hm'' hk' hw' =>
      have e1 := hu₀ _ he'; injection e1 with e1; subst e1
      simp only [Ty.subst, Ty.head, Option.some.injEq] at hO; subst hO
      obtain ⟨_, rfl, _⟩ := H.uniq.struct hm'' (H.sub _ hm)
      rw [hk] at hk'; cases hk'
      rw [hw] at hw'; exact (Option.some.inj hw').symm
termination_by structural h

theorem prog3_args {Pf P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    {Γ : Ctx S} {es : List (Expr S)} {ts : List (Ty S)} (h : TArgs P Δ Γ es ts) :
    ∀ {η : Env S} {G : List (Expr S)}, Agree Pf η (Γ.substC θ) → Expr.GuardedL G es →
      GOK3 Pf θ η G → ∃ vs, EU Pf η (Expr.substL θ es) vs ∧ VTys Pf vs (Ty.substL θ ts) :=
  match h with
  | .nil => fun _ _ _ => ⟨[], .nil, .nil⟩
  | .cons he hs => fun hA hg hG => by
    simp only [Expr.GuardedL] at hg
    obtain ⟨v, hv, hvt, hu⟩ := prog3_e H hΔ hΔs he hA hg.1 hG
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs hs hA hg.2 hG
    exact ⟨v :: vs, .cons hv hu hE, .cons hvt hvs⟩
termination_by structural h

/-- Entailment, under constraints that hold by their meaning, gives a
constraint that holds by its meaning. -/
theorem sem_ent {Pf P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    {Q : Constr S} (h : Ent P Δ Q) : Q.Shaped → Sem Pf (Q.subst θ) :=
  match h with
  | .Q_Named hN => fun _ => names_sem H.sub H.uniq H.wf hΔ hN
  | @Ent.Q_Concept _ _ _ C σs αs Qs hc hlen hall => fun _ => by
    obtain ⟨_, hQw⟩ := wf_concept H.wf (H.sub _ hc)
    simp only [Constr.subst, Ty.substL_eq]
    refine .concept (H.sub _ hc) (by simpa using hlen) (fun Q hQ => ?_)
    have := sem_entall H hΔ hΔs hall (shaped_map _ hQw) _ (List.mem_map.2 ⟨Q, hQ, rfl⟩)
    rwa [Constr.subst_comp θ hlen (hQw Q hQ)] at this
  | @Ent.Q_Req _ _ _ ps rs hrs => fun hsh => by
    obtain ⟨_, hshape⟩ := hsh
    simp only [Constr.subst]
    refine .requires (fun r' hr' vs hvs => ?_)
    obtain ⟨r, hr, rfl⟩ := List.mem_map.1 hr'
    have hA : Agree Pf (bindParams (ps.map (Param.subst θ)) vs) ((ctx ps).substC θ) := by
      rw [← ctx_subst]; exact agree_params hvs
    exact sem_reqs H hΔ hΔs hrs (fun r hr => (hshape r hr).guarded) r hr _ hA
termination_by structural h

theorem sem_entall {Pf P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    {Qs : List (Constr S)} (h : EntAll P Δ Qs) :
    (∀ Q ∈ Qs, Q.Shaped) → ∀ Q ∈ Qs, Sem Pf (Q.subst θ) :=
  match h with
  | .nil => fun _ _ hQ => nomatch hQ
  | .cons he hs => fun hsh Q hQ => by
    rcases List.mem_cons.1 hQ with e | hQ
    · rw [e]; exact sem_ent H hΔ hΔs he (hsh _ (List.mem_cons_self ..))
    · exact sem_entall H hΔ hΔs hs (fun Q h => hsh Q (List.mem_cons_of_mem _ h)) Q hQ
termination_by structural h

theorem sem_reqs {Pf P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    {Γ : Ctx S} {rs : List (Req S)} (h : ReqsOK P Δ Γ rs) :
    (∀ r ∈ rs, r.expr.Guarded []) → ∀ r ∈ rs, ∀ η : Env S, Agree Pf η (Γ.substC θ) →
      ∃ v, Eval Pf η (r.expr.subst θ) v ∧ VTy Pf ((r.subst θ).out v) (r.ty.subst θ) ∧
        ∀ v', Eval Pf η (r.expr.subst θ) v' → v' = v :=
  match h with
  | .nil => fun _ _ hr _ => nomatch hr
  | .cons ht hs => fun hg r hr η hA => by
    rcases List.mem_cons.1 hr with e | hr
    · rw [e]; exact prog3_e H hΔ hΔs ht hA (hg _ (List.mem_cons_self ..)) (gok3_nil _ _ _)
    · exact sem_reqs H hΔ hΔs hs (fun r h => hg r (List.mem_cons_of_mem _ h)) r hr η hA
  | .conv ht hc hs => fun hg r hr η hA => by
    rcases List.mem_cons.1 hr with e | hr
    · rw [e]
      obtain ⟨v, hv, hvt, hu⟩ := prog3_e H hΔ hΔs ht hA (hg _ (List.mem_cons_self ..)) (gok3_nil _ _ _)
      exact ⟨v, hv, vty_conv hvt (hc.subst θ).casts, hu⟩
    · exact sem_reqs H hΔ hΔs hs (fun r h => hg r (List.mem_cons_of_mem _ h)) r hr η hA
termination_by structural h
end


/-- Progress for a step of a loop. -/
theorem prog3_step {Pf P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    {Γ : Ctx S} {x : Name} {s : Step S} {τ : Ty S} (h : TStep P Δ Γ x s τ) {η : Env S}
    (hA : Agree Pf η (Γ.substC θ)) (hg : s.Guarded) :
    ∃ v, EStep Pf η (s.subst θ) v ∧ VTy Pf v (τ.subst θ) ∧
      ∀ v', EStep Pf η (s.subst θ) v' → v' = v := by
  cases h with
  | T_Assign he =>
    obtain ⟨v, hv, hvt, hu⟩ := prog3_e H hΔ hΔs he hA hg (gok3_nil _ _ _)
    simp only [Step.subst]
    refine ⟨v, .E_Assign hv, hvt, fun v' h' => ?_⟩
    cases h' with
    | E_Assign h1 => exact hu _ h1
  | T_StepIf h₀ h₁ h₂ =>
    simp only [Step.Guarded] at hg
    obtain ⟨hg₀, hg₁, hg₂⟩ := hg
    obtain ⟨v₀, hv₀, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs h₀ hA hg₀ (gok3_nil _ _ _)
    simp only [Ty.subst] at hvt₀
    obtain ⟨c₀, rfl, hc₀⟩ := vty_atom hvt₀
    simp only [Step.subst]
    rcases S.bool_cases c₀ hc₀ with rfl | rfl
    · have hG := gok3_then hv₀ (gok3_nil _ _ _)
      rw [List.append_nil] at hG
      obtain ⟨v, hv, hvt, hu⟩ := prog3_e H hΔ hΔs h₁ hA hg₁ hG
      refine ⟨v, .E_StepTrue hv₀ hv, hvt, fun v' h' => ?_⟩
      cases h' with
      | E_StepTrue _ h1 => exact hu _ h1
      | E_StepFalse h0 _ =>
        have e := hu₀ _ h0; injection e with e; exact absurd e.symm S.tt_ne_ff
    · have hG := gok3_else hv₀ (gok3_nil _ _ _)
      rw [List.append_nil] at hG
      obtain ⟨v, hv, hvt, hu⟩ := prog3_e H hΔ hΔs h₂ hA hg₂ hG
      refine ⟨v, .E_StepFalse hv₀ hv, hvt, fun v' h' => ?_⟩
      cases h' with
      | E_StepTrue h0 _ =>
        have e := hu₀ _ h0; injection e with e; exact absurd e S.tt_ne_ff
      | E_StepFalse _ h2 => exact hu _ h2

/-- Progress for a body, with uniqueness.  The loop is built step by step
(`seq_exists`); its uniqueness by induction over the count. -/
theorem prog3_body {Pf P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    {Γ : Ctx S} {B : Body S} {τ : Ty S} (h : TBody P Δ Γ B τ) :
    ∀ {η : Env S} {ro : List Name}, Agree Pf η (Γ.substC θ) → B.Cond ro →
      ∃ v, EBody Pf η (B.subst θ) v ∧ VTy Pf v (τ.subst θ) ∧
        ∀ v', EBody Pf η (B.subst θ) v' → v' = v := by
  induction h with
  | T_Decl he _ ih =>
    intro η ro hA hc
    simp only [Body.Cond] at hc
    obtain ⟨v, hv, hvt, hu⟩ := prog3_e H hΔ hΔs he hA hc.1 (gok3_nil _ _ _)
    obtain ⟨w, hw, hwt, hwu⟩ := ih (agree_cons hA hvt) hc.2
    simp only [Body.subst]
    refine ⟨w, .E_Decl hv hw, hwt, fun v' h' => ?_⟩
    cases h' with
    | E_Decl h1 h2 =>
      obtain rfl := hu _ h1
      exact hwu _ h2
  | T_Return he =>
    intro η ro hA hc
    simp only [Body.Cond] at hc
    obtain ⟨v, hv, hvt, hu⟩ := prog3_e H hΔ hΔs he hA hc (gok3_nil _ _ _)
    simp only [Body.subst]
    refine ⟨v, .E_Return hv, hvt, fun v' h' => ?_⟩
    cases h' with
    | E_Return h1 => exact hu _ h1
  | T_Branch h₀ h₁ h₂ =>
    intro η ro hA hc
    simp only [Body.Cond] at hc
    obtain ⟨hg₀, hg₁, hg₂⟩ := hc
    obtain ⟨v₀, hv₀, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs h₀ hA hg₀ (gok3_nil _ _ _)
    simp only [Ty.subst] at hvt₀
    obtain ⟨c₀, rfl, hc₀⟩ := vty_atom hvt₀
    simp only [Body.subst]
    rcases S.bool_cases c₀ hc₀ with rfl | rfl
    · have hG := gok3_then hv₀ (gok3_nil _ _ _)
      rw [List.append_nil] at hG
      obtain ⟨v, hv, hvt, hu⟩ := prog3_e H hΔ hΔs h₁ hA hg₁ hG
      refine ⟨v, .E_BranchTrue hv₀ hv, hvt, fun v' h' => ?_⟩
      cases h' with
      | E_BranchTrue _ h1 => exact hu _ h1
      | E_BranchFalse h0 _ =>
        have e := hu₀ _ h0; injection e with e; exact absurd e.symm S.tt_ne_ff
    · have hG := gok3_else hv₀ (gok3_nil _ _ _)
      rw [List.append_nil] at hG
      obtain ⟨v, hv, hvt, hu⟩ := prog3_e H hΔ hΔs h₂ hA hg₂ hG
      refine ⟨v, .E_BranchFalse hv₀ hv, hvt, fun v' h' => ?_⟩
      cases h' with
      | E_BranchTrue h0 _ =>
        have e := hu₀ _ h0; injection e with e; exact absurd e S.tt_ne_ff
      | E_BranchFalse _ h2 => exact hu _ h2
  | @T_Loop Γ i n x s τ hn hx hs =>
    intro η ro hA hc
    simp only [Body.Cond] at hc
    obtain ⟨_, _, _, _, hgs⟩ := hc
    obtain ⟨vn, hvn, hvnt⟩ := hA _ _ (lookup_substC hn)
    simp only [Ty.subst] at hvnt
    obtain ⟨c, rfl, _⟩ := vty_atom hvnt
    have hx' := lookup_substC (θ := θ) hx
    obtain ⟨v₀, hv₀, hvt₀⟩ := hA _ _ hx'
    have step : ∀ k (v : Value S), VTy Pf v (τ.subst θ) →
        ∃ v', (EStep Pf ((i, .atom (S.index k)) :: (x, v) :: η) (s.subst θ) v' ∧
          ∀ v'', EStep Pf ((i, .atom (S.index k)) :: (x, v) :: η) (s.subst θ) v'' → v'' = v') ∧
          VTy Pf v' (τ.subst θ) := by
      intro k v hv
      obtain ⟨v', h1, h2, h3⟩ := prog3_step H hΔ hΔs hs
        (agree_cons (agree_set hA hx' hv) (.atom (index_size k))) hgs
      exact ⟨v', ⟨h1, h3⟩, h2⟩
    obtain ⟨w, hw0, hw⟩ := seq_exists (Q := fun v => VTy Pf v (τ.subst θ)) v₀ hvt₀ step
    simp only [Body.subst]
    refine ⟨w (S.count c), .E_Loop hvn (hw0 ▸ hv₀) (fun k _ => (hw k).2.1) rfl, (hw _).1,
      fun v' h' => ?_⟩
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
          exact (hw k).2.2 _ h2
      subst hv'; exact key _ (Nat.le_refl _)

/-- A declaration that is ok and meets the conditions, among declarations
that are total, is total. -/
theorem decl_total3 {Pf P : List (Decl S)} (H : Hyp Pf P) {d : Decl S} (hd : DeclOK P d)
    (hc : d.Cond) : TotalT Pf d := by
  cases hd with
  | D_Concept _ _ => trivial
  | @D_Fun τ f ps B _ _ hB =>
    intro vs hvs
    have hA : Agree Pf (bindParams ps vs) ((ctx ps).substC []) := by
      rw [substC_nil]; exact agree_params hvs
    have := prog3_body H (Δ := []) (θ := []) (fun _ h => nomatch h) (fun _ h => nomatch h) hB hA hc
    simpa only [Body.subst_nil, Ty.subst_nil] using this
  | @D_Template αs Qs τ f ps B _ hQ _ _ hB =>
    intro σs _ hsem vs hvs
    have hA : Agree Pf (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs)
        ((ctx ps).substC (TSubst.mk αs σs)) := by
      rw [← ctx_subst]; exact agree_params hvs
    exact prog3_body H hsem (fun Q h => (hQ Q h).shaped) hB hA hc
  | @D_Struct O fs c _ hcall =>
    cases hcall with
    | none => trivial
    | @some τ ps B _ _ hB =>
      intro ws vs hws hvs
      have hA : Agree Pf (bindParams ps vs ++ bindFields fs ws) ((ctx ps ++ fieldCtx fs).substC []) := by
        rw [substC_nil]; exact agree_call hvs hws
      have := prog3_body H (Δ := []) (θ := []) (fun _ h => nomatch h) (fun _ h => nomatch h) hB hA hc
      simpa only [Body.subst_nil, Ty.subst_nil] using this
  | @D_StructTemplate αs Qs O fs c _ hQ _ hcall =>
    cases hcall with
    | none => trivial
    | @some τ ps B _ _ hB =>
      intro σs _ hsem ws vs hws hvs
      have hA : Agree Pf (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)) ws)
          ((ctx ps ++ fieldCtx fs).substC (TSubst.mk αs σs)) := by
        rw [substC_append, ← ctx_subst, ← fieldCtx_subst]; exact agree_call hvs hws
      exact prog3_body H hsem (fun Q h => (hQ Q h).shaped) hB hA hc

/-- By induction over the declarations: each is total.  A template is total
at every `σ̄` at which its constraints hold by their meaning, proved at its
own place, from the declarations before it; the declarations its required
expressions reach at `σ̄` (which may come after it)
enter only through that meaning. -/
theorem decls_total3 {Pf : List (Decl S)} (hU : Unique3 Pf) (hC : Coherent Pf) (hW : WF Pf) :
    ∀ (ds pre : List (Decl S)), (∀ d, d ∈ pre ++ ds → d ∈ Pf) → DeclsOK pre ds →
      (∀ d ∈ ds, d.Cond) → (∀ d ∈ pre, TotalT Pf d) → ∀ d ∈ pre ++ ds, TotalT Pf d := by
  intro ds
  induction ds with
  | nil => intro pre _ _ _ hT; simpa using hT
  | cons d ds ih =>
    intro pre hsub hok hc hT
    have hd : TotalT Pf d :=
      decl_total3 ⟨fun e he => hsub e (List.mem_append_left _ he), hU, hC, hW, hT⟩ hok.1
        (hc d (List.mem_cons_self ..))
    have h := ih (pre ++ [d]) (by simpa using hsub) hok.2
      (fun e he => hc e (List.mem_cons_of_mem _ he))
      (by
        intro e he
        rcases List.mem_append.1 he with he | he
        · exact hT e he
        · simp at he; subst he; exact hd)
    simpa using h

theorem wf_decls : ∀ (ds pre : List (Decl S)), DeclsOK pre ds → ∀ d ∈ ds, ∃ P, DeclOK P d
  | [], _, _, _, h => nomatch h
  | d :: ds, pre, h, e, he => by
    rcases List.mem_cons.1 he with rfl | he
    · exact ⟨pre, h.1⟩
    · exact wf_decls ds _ h.2 e he


/-! ## Fewer declarations -/

mutual
theorem Eval.mono {P Q : List (Decl S)} (hs : ∀ d, d ∈ P → d ∈ Q) {η : Env S} {e : Expr S}
    {v : Value S} (h : Eval P η e v) : Eval Q η e v :=
  match h with
  | .E_Var hl => .E_Var hl
  | .E_Const => .E_Const
  | .E_Un h1 hw => .E_Un (Eval.mono hs h1) hw
  | .E_Op h1 h2 hv => .E_Op (Eval.mono hs h1) (Eval.mono hs h2) hv
  | .E_Div h1 h2 hv => .E_Div (Eval.mono hs h1) (Eval.mono hs h2) hv
  | .E_True h0 h1 => .E_True (Eval.mono hs h0) (Eval.mono hs h1)
  | .E_False h0 h2 => .E_False (Eval.mono hs h0) (Eval.mono hs h2)
  | .E_Call hm hts ha hb => .E_Call (hs _ hm) hts (EArgs.mono hs ha) (EBody.mono hs hb)
  | .E_Use hm hi hts ha hb => .E_Use (hs _ hm) hi hts (EArgs.mono hs ha) (EBody.mono hs hb)
  | .E_Obj he hm ha hb =>
    .E_Obj (Eval.mono hs he) (hs _ hm) (EArgs.mono hs ha) (EBody.mono hs hb)
  | .E_ObjUse he hm hi ha hb =>
    .E_ObjUse (Eval.mono hs he) (hs _ hm) hi (EArgs.mono hs ha) (EBody.mono hs hb)
  | .E_Agg ha => .E_Agg (EArgs.mono hs ha)
  | .E_Mem he hO hm hk hv => .E_Mem (Eval.mono hs he) hO (hs _ hm) hk hv
  | .E_Cast h1 hw => .E_Cast (Eval.mono hs h1) hw
  | .E_Cid => .E_Cid
termination_by structural h
theorem EArgs.mono {P Q : List (Decl S)} (hs : ∀ d, d ∈ P → d ∈ Q) {η : Env S}
    {es : List (Expr S)} {vs : List (Value S)} (h : EArgs P η es vs) : EArgs Q η es vs :=
  match h with
  | .nil => .nil
  | .cons he ha => .cons (Eval.mono hs he) (EArgs.mono hs ha)
termination_by structural h
theorem EStep.mono {P Q : List (Decl S)} (hs : ∀ d, d ∈ P → d ∈ Q) {η : Env S} {s : Step S}
    {v : Value S} (h : EStep P η s v) : EStep Q η s v :=
  match h with
  | .E_Assign he => .E_Assign (Eval.mono hs he)
  | .E_StepTrue h0 h1 => .E_StepTrue (Eval.mono hs h0) (Eval.mono hs h1)
  | .E_StepFalse h0 h2 => .E_StepFalse (Eval.mono hs h0) (Eval.mono hs h2)
termination_by structural h
theorem EBody.mono {P Q : List (Decl S)} (hs : ∀ d, d ∈ P → d ∈ Q) {η : Env S} {B : Body S}
    {v : Value S} (h : EBody P η B v) : EBody Q η B v :=
  match h with
  | .E_Decl he hB => .E_Decl (Eval.mono hs he) (EBody.mono hs hB)
  | .E_Return he => .E_Return (Eval.mono hs he)
  | .E_BranchTrue h0 h1 => .E_BranchTrue (Eval.mono hs h0) (Eval.mono hs h1)
  | .E_BranchFalse h0 h2 => .E_BranchFalse (Eval.mono hs h0) (Eval.mono hs h2)
  | .E_Loop hn hx hst hv => .E_Loop hn hx (fun k hk => EStep.mono hs (hst k hk)) hv
termination_by structural h
end

mutual
theorem VTy.mono {P Q : List (Decl S)} (hs : ∀ d, d ∈ P → d ∈ Q) {v : Value S} {τ : Ty S}
    (h : VTy P v τ) : VTy Q v τ :=
  match h with
  | .atom hc => .atom hc
  | .tuple hm hvs => .tuple (hs _ hm) (VTys.mono hs hvs)
  | .tupleApp hm hl hvs => .tupleApp (hs _ hm) hl (VTys.mono hs hvs)
termination_by structural h
theorem VTys.mono {P Q : List (Decl S)} (hs : ∀ d, d ∈ P → d ∈ Q) {vs : List (Value S)}
    {ts : List (Ty S)} (h : VTys P vs ts) : VTys Q vs ts :=
  match h with
  | .nil => .nil
  | .cons h1 h2 => .cons (VTy.mono hs h1) (VTys.mono hs h2)
termination_by structural h
end

theorem Picks.mono {P Q : List (Decl S)} (hs : ∀ d, d ∈ P → d ∈ Q) {f : Name} {ts : List (Ty S)}
    {ps : List (Param S)} {B : Body S} : Picks P f ts ps B → Picks Q f ts ps B
  | .inl ⟨τ, hm, h⟩ => .inl ⟨τ, hs _ hm, h⟩
  | .inr ⟨h, τ₀, ps₀, B₀, σs, τ, hm, hi, hts⟩ => .inr ⟨h, τ₀, ps₀, B₀, σs, τ, hs _ hm, hi, hts⟩

/-- Clause 2b of a program holds of the declarations before any point. -/
theorem Coherent.mono {P Q : List (Decl S)} (hs : ∀ d, d ∈ P → d ∈ Q) (hC : Coherent Q) :
    Coherent P := fun h1 h2 hne hvs hb1 hb2 =>
  hC (h1.mono hs) (h2.mono hs) hne (VTys.mono hs hvs) (EBody.mono hs hb1) (EBody.mono hs hb2)

/-! ## The theorems -/

/-- Every declaration of an admitted program is total. -/
theorem program_total3 (p : Program S) {R : Ranking p.decls} (had : p.admitted R) :
    ∀ d ∈ p.decls, TotalT p.decls d := by
  have hok := items_decls p.items [] had.ok
  have h := decls_total3 had.unique had.coherent (wf_decls _ [] hok) p.decls [] (by simp) hok had.cond
    (fun _ h => nomatch h)
  simpa using h

theorem program_hyp (p : Program S) {R : Ranking p.decls} (had : p.admitted R) :
    Hyp p.decls p.decls :=
  ⟨fun _ h => h, had.unique, had.coherent, wf_decls _ [] (items_decls p.items [] had.ok),
    program_total3 p had⟩

/-- A closed constraint entailed among the declarations holds by its meaning. -/
theorem sem_of_ent (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {Qs : List (Constr S)} (hQ : EntAll p.decls [] Qs)
    (hs : ∀ Q ∈ Qs, Q.Shaped) : ∀ Q ∈ Qs, Sem p.decls Q := by
  intro Q hQm
  have := sem_entall (program_hyp p had) (Δ := []) (θ := []) (fun _ h => nomatch h)
    (fun _ h => nomatch h) hQ hs Q hQm
  rwa [Constr.subst_nil] at this

/-- **Theorem `thm:fjlt:functions`, total functions.**  Let `f` be a function
of an admitted program.  At any values `v̄` of the types of its parameters there is
exactly one `v` with `[x̄ ↦ v̄] ⊢ B ⇓ v`, and `v` has the type that `f`
returns. -/
theorem functions_total (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {τ : Ty S} {f : Name} {ps : List (Param S)} {B : Body S}
    (hd : Decl.func none τ f ps B ∈ p.decls) (vs : List (Value S))
    (hvs : VTys p.decls vs (ps.map Param.ty)) :
    ∃ v, EBody p.decls (bindParams ps vs) B v ∧ VTy p.decls v τ ∧
      ∀ v', EBody p.decls (bindParams ps vs) B v' → v' = v :=
  program_total3 p had _ hd vs hvs

/-- **Theorem `thm:fjlt:templates`, total templates.**  The instance of a
template at types `σ̄` whose constraints are entailed among the declarations
is total in the same sense. -/
theorem templates_total (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {h : Header S} {τ : Ty S} {f : Name} {ps : List (Param S)}
    {B : Body S} (hd : Decl.func (some h) τ f ps B ∈ p.decls) {σs : List (Ty S)}
    (hlen : σs.length = h.params.length)
    (hQ : EntAll p.decls [] (h.reqs.map (Constr.subst (TSubst.mk h.params σs))))
    (vs : List (Value S))
    (hvs : VTys p.decls vs ((ps.map (Param.subst (TSubst.mk h.params σs))).map Param.ty)) :
    ∃ v, EBody p.decls (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs)
        (B.subst (TSubst.mk h.params σs)) v ∧ VTy p.decls v (τ.subst (TSubst.mk h.params σs)) ∧
      ∀ v', EBody p.decls (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs)
        (B.subst (TSubst.mk h.params σs)) v' → v' = v := by
  obtain ⟨_, hQw, _, _⟩ := wf_template (program_hyp p had).wf hd
  have hsem := sem_of_ent p had hQ (shaped_map _ hQw)
  exact program_total3 p had _ hd σs hlen
    (fun Q hQm => hsem _ (List.mem_map.2 ⟨Q, hQm, rfl⟩)) vs hvs

/-- The call operator of a struct, at any values of its fields and of its
parameters. -/
theorem call_operators_total (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {O : Name} {fs : List (Ty S × Name)} {τ : Ty S}
    {ps : List (Param S)} {B : Body S} (hd : Decl.struct none O fs (some ⟨τ, ps, B⟩) ∈ p.decls)
    (ws vs : List (Value S)) (hws : VTys p.decls ws (fs.map Prod.fst))
    (hvs : VTys p.decls vs (ps.map Param.ty)) :
    ∃ v, EBody p.decls (bindParams ps vs ++ bindFields fs ws) B v ∧ VTy p.decls v τ ∧
      ∀ v', EBody p.decls (bindParams ps vs ++ bindFields fs ws) B v' → v' = v :=
  program_total3 p had _ hd ws vs hws hvs

/-- The call operator of the instance of a struct template at `σ̄` whose
constraints are entailed. -/
theorem struct_templates_total (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {h : Header S} {O : Name} {fs : List (Ty S × Name)} {τ : Ty S}
    {ps : List (Param S)} {B : Body S}
    (hd : Decl.struct (some h) O fs (some ⟨τ, ps, B⟩) ∈ p.decls) {σs : List (Ty S)}
    (hlen : σs.length = h.params.length)
    (hQ : EntAll p.decls [] (h.reqs.map (Constr.subst (TSubst.mk h.params σs))))
    (ws vs : List (Value S))
    (hws : VTys p.decls ws ((fs.map fun f => (f.1.subst (TSubst.mk h.params σs), f.2)).map Prod.fst))
    (hvs : VTys p.decls vs ((ps.map (Param.subst (TSubst.mk h.params σs))).map Param.ty)) :
    ∃ v, EBody p.decls (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk h.params σs), f.2)) ws)
        (B.subst (TSubst.mk h.params σs)) v ∧ VTy p.decls v (τ.subst (TSubst.mk h.params σs)) ∧
      ∀ v', EBody p.decls (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk h.params σs), f.2)) ws)
        (B.subst (TSubst.mk h.params σs)) v' → v' = v := by
  obtain ⟨_, hQw, _, _⟩ := wf_struct_t (program_hyp p had).wf hd
  have hsem := sem_of_ent p had hQ (shaped_map _ hQw)
  exact program_total3 p had _ hd σs hlen
    (fun Q hQm => hsem _ (List.mem_map.2 ⟨Q, hQm, rfl⟩)) ws vs hws hvs

theorem items_bool3 : ∀ (is : List (Item S)) (pre : List (Decl S)), ItemsOK pre is →
    DeclsOK [] pre → (∀ d ∈ pre ++ Item.decls is, d.Cond) →
    (∀ t ∈ Item.tests is, t.Guarded []) → Unique3 (pre ++ Item.decls is) →
    Coherent (pre ++ Item.decls is) → ItemsBool pre is
  | [], _, _, _, _, _, _, _ => trivial
  | .decl d :: is, pre, hok, hpre, hc, hg, hU, hC => by
    have hpre' : DeclsOK [] (pre ++ [d]) := by
      have key : ∀ (a b : List (Decl S)), DeclsOK a b → DeclOK (a ++ b) d → DeclsOK a (b ++ [d]) := by
        intro a b
        induction b generalizing a with
        | nil => intro _ h; simpa [DeclsOK] using h
        | cons e b ih => intro h hd; exact ⟨h.1, ih _ h.2 (by simpa using hd)⟩
      exact key [] pre hpre (by simpa using hok.1)
    exact items_bool3 is (pre ++ [d]) hok.2 hpre' (by simpa [Item.decls] using hc)
      (by simpa [Item.tests] using hg) (by simpa [Item.decls] using hU)
      (hC.mono (fun x h => by simpa [Item.decls] using h))
  | .test t :: is, pre, hok, hpre, hc, hg, hU, hC => by
    simp only [Item.decls, Item.tests] at hc hg hU hC
    have hsub : ∀ d, d ∈ pre → d ∈ pre ++ Item.decls is := fun d h => List.mem_append_left _ h
    have hU' := hU.mono hsub
    have hC' : Coherent pre := hC.mono hsub
    have hW := wf_decls _ [] hpre
    have hT := decls_total3 hU' hC' hW pre [] (by simp) hpre
      (fun d h => hc d (List.mem_append_left _ h)) (fun _ h => nomatch h)
    have H : Hyp pre pre := ⟨fun _ h => h, hU', hC', hW, by simpa using hT⟩
    obtain ⟨v, hv, hvt, hu⟩ := prog3_e H (Δ := []) (θ := []) (fun _ h => nomatch h)
      (fun _ h => nomatch h) hok.1 (agree_nil _ _) (hg t (List.mem_cons_self ..)) (gok3_nil _ _ _)
    rw [Expr.subst_nil] at hv hu
    simp only [Ty.subst] at hvt
    obtain ⟨c, rfl, hcb⟩ := vty_atom hvt
    refine ⟨⟨c, hv, S.bool_cases c hcb, hu⟩, ?_⟩
    exact items_bool3 is pre hok.2 hpre hc (fun t' h => hg t' (List.mem_cons_of_mem _ h)) hU hC

/-- **Corollary**: every test of an admitted program evaluates, among the
declarations before it, to exactly one value, `true` or `false`. -/
theorem tests_boolean (p : Program S) {R : Ranking p.decls} (had : p.admitted R) :
    ItemsBool [] p.items :=
  items_bool3 p.items [] had.ok trivial (by simpa [Program.decls] using had.cond) had.guarded
    (by simpa [Program.decls] using had.unique)
    (Coherent.mono (fun x h => by simpa [Program.decls] using h) had.coherent)


/-! ## The substitution lemma: an instance is typed as a function

`thm:fjlt:templates` in its syntactic reading: the instance of a template at
`σ̄`, whose constraints are entailed in declarations `P'` extending those
before the template, is typed in `P'` under no constraint.  A required
expression becomes the expression its entailment types at `σ̄`, with the
arguments put for its parameters (`vsub_e`). -/

theorem entall_mem {P : List (Decl S)} {Δ : List (Constr S)} :
    ∀ {Qs : List (Constr S)}, EntAll P Δ Qs → ∀ {Q : Constr S}, Q ∈ Qs → Ent P Δ Q
  | _, .nil, _, h => nomatch h
  | _, .cons he hs, _, h => by
    rcases List.mem_cons.1 h with e | h
    · rw [e]; exact he
    · exact entall_mem hs h

theorem reqs_mem {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} :
    ∀ {rs : List (Req S)}, ReqsOK P Δ Γ rs → ∀ {r : Expr S} {τ : Ty S},
      (⟨r, .sameAs, τ⟩ : Req S) ∈ rs → Typed P Δ Γ r τ
  | _, .nil, _, _, h => nomatch h
  | _, .cons ht hs, _, _, h => by
    rcases List.mem_cons.1 h with e | h
    · cases e; exact ht
    · exact reqs_mem hs h
  | _, .conv _ _ hs, _, _, h => by
    rcases List.mem_cons.1 h with e | h
    · cases e
    · exact reqs_mem hs h

theorem reqs_mem_conv {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} :
    ∀ {rs : List (Req S)}, ReqsOK P Δ Γ rs → ∀ {r : Expr S} {τ : Ty S},
      (⟨r, .convertibleTo, τ⟩ : Req S) ∈ rs → ∃ τ', Typed P Δ Γ r τ' ∧ Converts τ' τ
  | _, .nil, _, _, h => nomatch h
  | _, .cons _ hs, _, _, h => by
    rcases List.mem_cons.1 h with e | h
    · cases e
    · exact reqs_mem_conv hs h
  | _, .conv ht hc hs, _, _, h => by
    rcases List.mem_cons.1 h with e | h
    · cases e; exact ⟨_, ht, hc⟩
    · exact reqs_mem_conv hs h

theorem targs_lookup {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} :
    ∀ {es : List (Expr S)} {ts : List (Ty S)}, TArgs P Δ Γ es ts → ∀ (xs : List Name) {x : Name}
      {τ : Ty S}, (xs.zip ts).lookup x = some τ →
      ∃ e, (xs.zip es).lookup x = some e ∧ Typed P Δ Γ e τ
  | _, _, .nil, xs, _, _, h => by cases xs <;> simp at h
  | _, _, .cons _ _, [], _, _, h => by simp at h
  | _, _, .cons he hs, y :: xs, x, _, h => by
    simp only [List.zip_cons_cons] at h ⊢
    by_cases e : x = y
    · subst e; rw [lookup_hd] at h ⊢; cases h; exact ⟨_, rfl, he⟩
    · rw [lookup_tl _ _ e] at h ⊢; exact targs_lookup hs xs h

theorem constrs_comp {P : List (Decl S)} {αs : List Name} {σs : List (Ty S)} (θ : TSubst S)
    (hl : σs.length = αs.length) {Qs : List (Constr S)} (h : ∀ Q ∈ Qs, QOK P αs Q) :
    (Qs.map (Constr.subst (TSubst.mk αs σs))).map (Constr.subst θ) =
      Qs.map (Constr.subst (TSubst.mk αs (σs.map (Ty.subst θ)))) := by
  rw [List.map_map]
  exact List.map_congr_left (fun Q hQ => Constr.subst_comp θ hl (h Q hQ))

mutual
/-- Expressions typed under no constraint put for the variables of a context. -/
theorem vsub_e {P : List (Decl S)} {Γ₀ Γ' : Ctx S} {ρ : List (Name × Expr S)}
    (hρ : ∀ x τ, Γ₀.lookup x = some τ → ∃ e, ρ.lookup x = some e ∧ Typed P [] Γ' e τ)
    {e : Expr S} {τ : Ty S} (h : Typed P [] Γ₀ e τ) : Typed P [] Γ' (e.substVars ρ) τ :=
  match h with
  | .T_Var hl => by
    obtain ⟨e, he, ht⟩ := hρ _ _ hl
    simp only [Expr.substVars, he, Option.getD_some]; exact ht
  | .T_Const hc => .T_Const hc
  | .T_Un hu he => .T_Un hu (vsub_e hρ he)
  | .T_Op hb h1 h2 => .T_Op hb (vsub_e hρ h1) (vsub_e hρ h2)
  | .T_Div hb h1 h2 => .T_Div hb (vsub_e hρ h1) (vsub_e hρ h2)
  | .T_Choice h0 h1 h2 => .T_Choice (vsub_e hρ h0) (vsub_e hρ h1) (vsub_e hρ h2)
  | .T_Cast he hc => .T_Cast (vsub_e hρ he) hc
  | .T_Call hm hts ha => .T_Call hm hts (vsub_args hρ ha)
  | .T_Use hm hlen hQ hts ha hτ => .T_Use hm hlen hQ hts (vsub_args hρ ha) hτ
  | .T_Req hN _ _ _ => (names_nil' hN).elim
  | .T_Conv hN _ _ _ => (names_nil' hN).elim
  | .T_Obj he hm ha => .T_Obj (vsub_e hρ he) hm (vsub_args hρ ha)
  | .T_ObjUse he hm hlen hQ ha hτ => .T_ObjUse (vsub_e hρ he) hm hlen hQ (vsub_args hρ ha) hτ
  | .T_Agg hm ha => .T_Agg hm (vsub_args hρ ha)
  | .T_AggUse hm hlen hσ hQ ha => .T_AggUse hm hlen hσ hQ (vsub_args hρ ha)
  | .T_Mem he hm hf => .T_Mem (vsub_e hρ he) hm hf
  | .T_MemUse he hm hl hf hτ => .T_MemUse (vsub_e hρ he) hm hl hf hτ
  | .T_Cid hm hl => .T_Cid hm hl
termination_by structural h
theorem vsub_args {P : List (Decl S)} {Γ₀ Γ' : Ctx S} {ρ : List (Name × Expr S)}
    (hρ : ∀ x τ, Γ₀.lookup x = some τ → ∃ e, ρ.lookup x = some e ∧ Typed P [] Γ' e τ)
    {es : List (Expr S)} {ts : List (Ty S)} (h : TArgs P [] Γ₀ es ts) :
    TArgs P [] Γ' (Expr.substVarsL ρ es) ts :=
  match h with
  | .nil => .nil
  | .cons he hs => .cons (vsub_e hρ he) (vsub_args hρ hs)
termination_by structural h
end

/-- What `Δ` names is entailed where `Δ` is, at `θ`. -/
theorem names_ent {P P' : List (Decl S)} (hsub : ∀ d, d ∈ P → d ∈ P') (hU : Unique3 P')
    (hW : WF P') {Δ : List (Constr S)} {θ : TSubst S} (hΔ : ∀ Q ∈ Δ, Ent P' [] (Q.subst θ)) :
    ∀ {Q : Constr S}, Names P Δ Q → Ent P' [] (Q.subst θ)
  | _, .here hm => hΔ _ hm
  | _, .unfold hN hc hq rfl => by
    have ih := names_ent hsub hU hW hΔ hN
    simp only [Constr.subst] at ih
    cases ih with
    | Q_Named hN' => exact (names_nil' hN').elim
    | Q_Concept hc' hlen hall =>
      obtain ⟨rfl, rfl⟩ := hU.concept hc' (hsub _ hc)
      obtain ⟨_, hQ⟩ := wf_concept hW (hsub _ hc)
      have hl := hlen
      simp only [Ty.substL_eq, List.length_map] at hl
      rw [Constr.subst_comp θ hl (hQ _ hq)]
      have := entall_mem hall (List.mem_map.2 ⟨_, hq, rfl⟩)
      rwa [Ty.substL_eq] at this

mutual
theorem sub_e {P P' : List (Decl S)} (hsub : ∀ d, d ∈ P → d ∈ P') (hU : Unique3 P')
    (hW : WF P') {Δ : List (Constr S)} {θ : TSubst S} (hΔ : ∀ Q ∈ Δ, Ent P' [] (Q.subst θ))
    (hθ : ∀ α t, θ.lookup α = some t → TyOK P' [] t)
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} (h : Typed P Δ Γ e τ) :
    Typed P' [] (Γ.substC θ) (e.subst θ) (τ.subst θ) :=
  match h with
  | .T_Var hl => .T_Var (lookup_substC hl)
  | .T_Const hc => .T_Const hc
  | .T_Un hu he => .T_Un hu (sub_e hsub hU hW hΔ hθ he)
  | .T_Op hb h1 h2 => .T_Op hb (sub_e hsub hU hW hΔ hθ h1) (sub_e hsub hU hW hΔ hθ h2)
  | .T_Div hb h1 h2 => .T_Div hb (sub_e hsub hU hW hΔ hθ h1) (sub_e hsub hU hW hΔ hθ h2)
  | .T_Choice h0 h1 h2 =>
    .T_Choice (sub_e hsub hU hW hΔ hθ h0) (sub_e hsub hU hW hΔ hθ h1) (sub_e hsub hU hW hΔ hθ h2)
  | .T_Cast he hc => .T_Cast (sub_e hsub hU hW hΔ hθ he) (hc.subst θ)
  | .T_Cid hm hl => by
    simp only [Expr.subst, Ty.subst]
    exact .T_Cid (hsub _ hm) (by rw [Ty.substL_eq, List.length_map]; exact hl)
  | @Typed.T_Call _ _ _ _ f ts es τ ps B hm hts ha => by
    have ha' := sub_args hsub hU hW hΔ hθ ha
    subst hts
    obtain ⟨_, hpc, hτc⟩ := wf_func hW (hsub _ hm)
    simp only [Expr.subst]
    rw [Ty.subst_closed θ hτc, Ty.substL_eq, closed_map θ hpc]
    rw [Ty.substL_eq, closed_map θ hpc] at ha'
    exact .T_Call (hsub _ hm) rfl ha'
  | @Typed.T_Use _ _ _ _ f ts es τ' τ αs Qs ps B σs hm hlen hQ hts ha hτ => by
    have ha' := sub_args hsub hU hW hΔ hθ ha
    have hQ' := sub_entall hsub hU hW hΔ hθ hQ
    subst hts hτ
    obtain ⟨_, hQw, hpw, hτw⟩ := wf_template hW (hsub _ hm)
    simp only [Expr.subst]
    rw [targs_comp θ hlen hpw] at ha' ⊢
    rw [Ty.subst_comp θ hlen hτw]
    rw [constrs_comp θ hlen hQw] at hQ'
    exact .T_Use (hsub _ hm) (by simpa using hlen) hQ' (by rw [List.map_map]; rfl) ha' rfl
  | @Typed.T_Req _ _ _ _ _ ps rs r τ es hN hr ha he => by
    have ha' := sub_args hsub hU hW hΔ hθ ha
    subst he
    have hent := names_ent hsub hU hW hΔ hN
    simp only [Constr.subst] at hent
    cases hent with
    | Q_Named hN' => exact (names_nil' hN').elim
    | Q_Req hrs =>
      have hr' := reqs_mem hrs (List.mem_map.2 ⟨_, hr, rfl⟩)
      rw [Expr.subst_substVars, ← zip_map_right', ← Expr.substL_eq]
      rw [Ty.substL_eq, ← tys_subst] at ha'
      refine vsub_e (fun x τ hx => ?_) hr'
      rw [ctx_eq, names_subst] at hx
      exact targs_lookup ha' _ hx
  | @Typed.T_Conv _ _ _ _ _ ps rs r τ es hN hr ha he => by
    have ha' := sub_args hsub hU hW hΔ hθ ha
    subst he
    have hent := names_ent hsub hU hW hΔ hN
    simp only [Constr.subst] at hent
    cases hent with
    | Q_Named hN' => exact (names_nil' hN').elim
    | Q_Req hrs =>
      obtain ⟨τ', hr', hc⟩ := reqs_mem_conv hrs (List.mem_map.2 ⟨_, hr, rfl⟩)
      simp only [Expr.subst]
      rw [Expr.subst_substVars, ← zip_map_right', ← Expr.substL_eq]
      rw [Ty.substL_eq, ← tys_subst] at ha'
      refine .T_Cast (vsub_e (fun x τ hx => ?_) hr') hc.casts
      rw [ctx_eq, names_subst] at hx
      exact targs_lookup ha' _ hx
  | @Typed.T_Obj _ _ _ _ O e es fs τ ps B he hm ha => by
    have he' := sub_e hsub hU hW hΔ hθ he
    have ha' := sub_args hsub hU hW hΔ hθ ha
    obtain ⟨_, _, hcw⟩ := wf_struct hW (hsub _ hm)
    obtain ⟨hpw, hτw⟩ := hcw _ _ _ rfl
    simp only [Expr.subst, Ty.subst] at he' ⊢
    rw [Ty.subst_closed θ hτw]
    rw [Ty.substL_eq, closed_map θ hpw] at ha'
    exact .T_Obj he' (hsub _ hm) ha'
  | @Typed.T_ObjUse _ _ _ _ O σs e es αs Qs fs τ τ' ps B he hm hlen hQ ha hτ => by
    have he' := sub_e hsub hU hW hΔ hθ he
    have ha' := sub_args hsub hU hW hΔ hθ ha
    have hQ' := sub_entall hsub hU hW hΔ hθ hQ
    subst hτ
    obtain ⟨_, hQw, _, hcw⟩ := wf_struct_t hW (hsub _ hm)
    obtain ⟨hpw, hτw⟩ := hcw _ _ _ rfl
    simp only [Expr.subst, Ty.subst, Ty.substL_eq] at he' ⊢
    rw [Ty.subst_comp θ hlen hτw]
    rw [targs_comp θ hlen hpw, List.map_map] at ha'
    rw [constrs_comp θ hlen hQw] at hQ'
    exact .T_ObjUse he' (hsub _ hm) (by simpa using hlen) hQ' ha' rfl
  | @Typed.T_Agg _ _ _ _ O es fs c hm ha => by
    have ha' := sub_args hsub hU hW hΔ hθ ha
    obtain ⟨_, hfw, _⟩ := wf_struct hW (hsub _ hm)
    rw [Ty.substL_eq, closed_fields θ hfw] at ha'
    simp only [Expr.subst, Ty.subst]
    exact .T_Agg (hsub _ hm) ha'
  | @Typed.T_AggUse _ _ _ _ O σs es αs Qs fs c hm hlen hσ hQ ha => by
    have ha' := sub_args hsub hU hW hΔ hθ ha
    have hQ' := sub_entall hsub hU hW hΔ hθ hQ
    obtain ⟨_, hQw, hfw, _⟩ := wf_struct_t hW (hsub _ hm)
    rw [fields_comp θ hlen hfw, List.map_map] at ha'
    rw [constrs_comp θ hlen hQw] at hQ'
    have hσ' : ∀ σ' ∈ σs.map (Ty.subst θ), ∃ βs, TyOK P' βs σ' := by
      intro σ' hm'
      obtain ⟨σ, hσm, rfl⟩ := List.mem_map.1 hm'
      obtain ⟨βs, hβ⟩ := hσ σ hσm
      exact ⟨βs, hβ.subst_formed hsub hθ⟩
    simp only [Expr.subst, Ty.subst, Ty.substL_eq]
    exact .T_AggUse (hsub _ hm) (by simpa using hlen) hσ' hQ' ha'
  | @Typed.T_Mem _ _ _ _ O e y fs c τ he hm hf => by
    have he' := sub_e hsub hU hW hΔ hθ he
    obtain ⟨_, hfw, _⟩ := wf_struct hW (hsub _ hm)
    simp only [Expr.subst, Ty.subst] at he' ⊢
    rw [Ty.subst_closed θ (hfw _ (fieldTy_mem hf))]
    exact .T_Mem he' (hsub _ hm) hf
  | @Typed.T_MemUse _ _ _ _ O σs e y hd fs c τ τ' he hm hl hf hτ => by
    have he' := sub_e hsub hU hW hΔ hθ he
    subst hτ
    obtain ⟨_, _, hfw, _⟩ := wf_struct_t hW (hsub _ hm)
    simp only [Expr.subst, Ty.subst, Ty.substL_eq] at he' ⊢
    rw [Ty.subst_comp θ hl (hfw _ (fieldTy_mem hf))]
    exact .T_MemUse he' (hsub _ hm) (by simpa using hl) hf rfl
termination_by structural h
theorem sub_args {P P' : List (Decl S)} (hsub : ∀ d, d ∈ P → d ∈ P') (hU : Unique3 P')
    (hW : WF P') {Δ : List (Constr S)} {θ : TSubst S} (hΔ : ∀ Q ∈ Δ, Ent P' [] (Q.subst θ))
    (hθ : ∀ α t, θ.lookup α = some t → TyOK P' [] t)
    {Γ : Ctx S} {es : List (Expr S)} {ts : List (Ty S)} (h : TArgs P Δ Γ es ts) :
    TArgs P' [] (Γ.substC θ) (Expr.substL θ es) (Ty.substL θ ts) :=
  match h with
  | .nil => .nil
  | .cons he hs => .cons (sub_e hsub hU hW hΔ hθ he) (sub_args hsub hU hW hΔ hθ hs)
termination_by structural h
theorem sub_ent {P P' : List (Decl S)} (hsub : ∀ d, d ∈ P → d ∈ P') (hU : Unique3 P')
    (hW : WF P') {Δ : List (Constr S)} {θ : TSubst S} (hΔ : ∀ Q ∈ Δ, Ent P' [] (Q.subst θ))
    (hθ : ∀ α t, θ.lookup α = some t → TyOK P' [] t)
    {Q : Constr S} (h : Ent P Δ Q) : Ent P' [] (Q.subst θ) :=
  match h with
  | .Q_Named hN => names_ent hsub hU hW hΔ hN
  | @Ent.Q_Concept _ _ _ C σs αs Qs hc hlen hall => by
    have hall' := sub_entall hsub hU hW hΔ hθ hall
    obtain ⟨_, hQw⟩ := wf_concept hW (hsub _ hc)
    rw [constrs_comp θ hlen hQw] at hall'
    simp only [Constr.subst, Ty.substL_eq]
    exact .Q_Concept (hsub _ hc) (by simpa using hlen) hall'
  | @Ent.Q_Req _ _ _ ps rs hrs => by
    have hrs' := sub_reqs hsub hU hW hΔ hθ hrs
    simp only [Constr.subst]
    rw [← ctx_subst] at hrs'
    exact .Q_Req hrs'
termination_by structural h
theorem sub_entall {P P' : List (Decl S)} (hsub : ∀ d, d ∈ P → d ∈ P') (hU : Unique3 P')
    (hW : WF P') {Δ : List (Constr S)} {θ : TSubst S} (hΔ : ∀ Q ∈ Δ, Ent P' [] (Q.subst θ))
    (hθ : ∀ α t, θ.lookup α = some t → TyOK P' [] t)
    {Qs : List (Constr S)} (h : EntAll P Δ Qs) : EntAll P' [] (Qs.map (Constr.subst θ)) :=
  match h with
  | .nil => .nil
  | .cons he hs => .cons (sub_ent hsub hU hW hΔ hθ he) (sub_entall hsub hU hW hΔ hθ hs)
termination_by structural h
theorem sub_reqs {P P' : List (Decl S)} (hsub : ∀ d, d ∈ P → d ∈ P') (hU : Unique3 P')
    (hW : WF P') {Δ : List (Constr S)} {θ : TSubst S} (hΔ : ∀ Q ∈ Δ, Ent P' [] (Q.subst θ))
    (hθ : ∀ α t, θ.lookup α = some t → TyOK P' [] t)
    {Γ : Ctx S} {rs : List (Req S)} (h : ReqsOK P Δ Γ rs) :
    ReqsOK P' [] (Γ.substC θ) (rs.map (Req.subst θ)) :=
  match h with
  | .nil => .nil
  | .cons ht hs => .cons (sub_e hsub hU hW hΔ hθ ht) (sub_reqs hsub hU hW hΔ hθ hs)
  | .conv ht hc hs => .conv (sub_e hsub hU hW hΔ hθ ht) (hc.subst θ) (sub_reqs hsub hU hW hΔ hθ hs)
termination_by structural h
end


theorem sub_body {P P' : List (Decl S)} (hsub : ∀ d, d ∈ P → d ∈ P') (hU : Unique3 P')
    (hW : WF P') {Δ : List (Constr S)} {θ : TSubst S} (hΔ : ∀ Q ∈ Δ, Ent P' [] (Q.subst θ))
    (hθ : ∀ α t, θ.lookup α = some t → TyOK P' [] t)
    {Γ : Ctx S} {B : Body S} {τ : Ty S} (h : TBody P Δ Γ B τ) :
    TBody P' [] (Γ.substC θ) (B.subst θ) (τ.subst θ) := by
  induction h with
  | T_Decl he _ ih => exact .T_Decl (sub_e hsub hU hW hΔ hθ he) ih
  | T_Return he => exact .T_Return (sub_e hsub hU hW hΔ hθ he)
  | T_Branch h0 h1 h2 =>
    exact .T_Branch (sub_e hsub hU hW hΔ hθ h0) (sub_e hsub hU hW hΔ hθ h1) (sub_e hsub hU hW hΔ hθ h2)
  | T_Loop hn hx hs =>
    refine .T_Loop (lookup_substC hn) (lookup_substC hx) ?_
    cases hs with
    | T_Assign he => exact .T_Assign (sub_e hsub hU hW hΔ hθ he)
    | T_StepIf h0 h1 h2 =>
      exact .T_StepIf (sub_e hsub hU hW hΔ hθ h0) (sub_e hsub hU hW hΔ hθ h1) (sub_e hsub hU hW hΔ hθ h2)

/-- **The substitution lemma** (`thm:fjlt:templates`, the static half): a
template ok among the declarations `P` before it, at closed formed types
`σ̄` whose constraints are entailed in declarations `P'` that extend `P`, has an
instance typed in `P'` as a function, under no constraint. -/
theorem instance_typed {P P' : List (Decl S)} (hsub : ∀ d, d ∈ P → d ∈ P') (hU : Unique3 P')
    (hW : WF P') {αs : List Name} {Qs : List (Constr S)} {τ : Ty S} {f : Name}
    {ps : List (Param S)} {B : Body S} (hd : DeclOK P (.func (some ⟨αs, Qs⟩) τ f ps B))
    {σs : List (Ty S)} (hσ : ∀ σ ∈ σs, TyOK P' [] σ)
    (hQ : EntAll P' [] (Qs.map (Constr.subst (TSubst.mk αs σs)))) :
    TBody P' [] (ctx (ps.map (Param.subst (TSubst.mk αs σs)))) (B.subst (TSubst.mk αs σs))
      (τ.subst (TSubst.mk αs σs)) := by
  cases hd with
  | D_Template _ _ _ _ hB =>
    rw [ctx_subst]
    exact sub_body hsub hU hW (fun Q hQm => entall_mem hQ (List.mem_map.2 ⟨Q, hQm, rfl⟩))
        (fun _ _ ht => hσ _ (lookup_zip_mem ht)) hB

/-- The same for the call operator of a struct template. -/
theorem call_instance_typed {P P' : List (Decl S)} (hsub : ∀ d, d ∈ P → d ∈ P')
    (hU : Unique3 P') (hW : WF P') {αs : List Name} {Qs : List (Constr S)} {O : Name}
    {fs : List (Ty S × Name)} {τ : Ty S} {ps : List (Param S)} {B : Body S}
    (hd : DeclOK P (.struct (some ⟨αs, Qs⟩) O fs (some ⟨τ, ps, B⟩))) {σs : List (Ty S)}
    (hσ : ∀ σ ∈ σs, TyOK P' [] σ) (hQ : EntAll P' [] (Qs.map (Constr.subst (TSubst.mk αs σs)))) :
    TBody P' [] (ctx (ps.map (Param.subst (TSubst.mk αs σs))) ++
        fieldCtx (fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)))
      (B.subst (TSubst.mk αs σs)) (τ.subst (TSubst.mk αs σs)) := by
  cases hd with
  | D_StructTemplate _ _ _ hcall =>
    cases hcall with
    | some _ _ hB =>
      rw [ctx_subst, fieldCtx_subst, ← substC_append]
      exact sub_body hsub hU hW (fun Q hQm => entall_mem hQ (List.mem_map.2 ⟨Q, hQm, rfl⟩))
        (fun _ _ ht => hσ _ (lookup_zip_mem ht)) hB

/-! ## The listings

The programs of `Jlt.Featherweight.Listings` are admitted
(`listing1_admitted` to `listing4_admitted`, and those not printed), at the
ranking `funFirst`: `Unique3` by the names of the declarations, `Coherent`
(clause 2b) by the definitions a call can reach, the other rows by the
declarations.  In Listing 4 the
overload `times` and the instance of the template `times` at `bit_not<byte>`
both apply to a call annotated `bit_not<byte>, byte, size_t`; they agree at
all argument values (`over_inst`), since `~` applied `n` times is `~x` when
`n` is odd and `x` when it is even (`complN_mod`). -/

namespace Listings
open Four

/-! ### The rows of Table `tab:kernel-conditions` beyond the rules

The better-function row (at the ranking `funFirst`) and the rows of one
result type, for each listing. -/

/-- A ranking that puts a function before a template, as
[over.match.best.general]/2.4 does; asymmetric. -/
def funFirst (P : List (Decl S4)) : Ranking P where
  better _ _ a b := (∃ τ f ps B, a.1 = .func none τ f ps B) ∧ ∃ h τ f ps B, b.1 = .func (some h) τ f ps B
  asymm := by
    rintro _ _ a b ⟨_, ⟨h, τ, f, ps, B, hb⟩⟩ ⟨⟨τ', f', ps', B', hb'⟩, _⟩
    rw [hb] at hb'; cases hb'

/-- Where every call has at most one viable candidate, every ranking meets
the better-function row. -/
theorem oneBest_of_subsingleton {P : List (Decl S4)} (R : Ranking P)
    (h : ∀ {f ts c c'}, Viable P f ts c → Viable P f ts c' → c = c') : OneBest R :=
  fun _ _ ⟨c, hc⟩ => ⟨c, hc, fun _ hc' hne => absurd (h hc' hc) hne⟩

/-- At the ranking `funFirst`, the better-function row holds where, at each
call, at most one function and at most one instance of a template are
viable. -/
theorem oneBest_funFirst {P : List (Decl S4)}
    (hF : ∀ {f ts c c'}, Viable P f ts c → Viable P f ts c' → c.1.header = none →
      c'.1.header = none → c = c')
    (hT : ∀ {f ts c c'}, Viable P f ts c → Viable P f ts c' → c.1.header ≠ none →
      c'.1.header ≠ none → c = c') :
    OneBest (funFirst P) := by
  intro f ts ⟨c0, hc0⟩
  by_cases hex : ∃ c, Viable P f ts c ∧ c.1.header = none
  · obtain ⟨c, hc, hn⟩ := hex
    refine ⟨c, hc, fun c' hc' hne => ?_⟩
    by_cases hn' : c'.1.header = none
    · exact absurd (hF hc' hc hn' hn) hne
    · refine ⟨?_, ?_⟩
      · obtain ⟨_, ⟨τ, ps, B, he, _, _⟩ | ⟨h, τ, ps, B, he, _⟩⟩ := hc
        · exact ⟨τ, f, ps, B, he⟩
        · rw [he] at hn; simp [Decl.header] at hn
      · obtain ⟨_, ⟨τ, ps, B, he, _, _⟩ | ⟨h, τ, ps, B, he, _⟩⟩ := hc'
        · rw [he] at hn'; simp [Decl.header] at hn'
        · exact ⟨h, τ, f, ps, B, he⟩
  · refine ⟨c0, hc0, fun c' hc' hne => absurd ?_ hne⟩
    exact hT hc' hc0 (fun h => hex ⟨c', hc', h⟩) (fun h => hex ⟨c0, hc0, h⟩)

/-- The viable candidates among the declarations of Listing 4: the literal
operator, `gcd_steps`, `gcd`, the overload `times` at `bit_not<byte>, byte, size_t`, and
the template `times` at `F, T`, its arguments read off `ts`. -/
theorem viable4 {P : List (Decl S4)} (hsub : ∀ d, d ∈ P → d ∈ decls4) {f : Name}
    {ts : List (Ty S4)} {c : Cand S4} (h : Viable P f ts c) :
    (c = (litD, []) ∧ f = "operator\"\"_b") ∨ (c = (gcdStepsD, []) ∧ f = "gcd_steps") ∨
    (c = (gcdD, []) ∧ f = "gcd") ∨
    (c = (timesOverD, []) ∧ f = "times" ∧ ts = [tBitNot, tByte, tSize]) ∨
    (∃ F T, c = (timesD, [F, T]) ∧ f = "times" ∧ ts = [F, T, tSize]) := by
  obtain ⟨d, σs⟩ := c
  obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, hts⟩ | ⟨hd, τ, ps, B, rfl, hl, -, hts⟩⟩ := h
  · have := hsub _ hm
    simp [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD,
      gcdStepsD, gcdD, timesOverD] at this
    rcases this with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ |
      ⟨rfl, rfl, rfl, rfl⟩
    · exact .inl ⟨rfl, rfl⟩
    · exact .inr (.inl ⟨rfl, rfl⟩)
    · exact .inr (.inr (.inl ⟨rfl, rfl⟩))
    · exact .inr (.inr (.inr (.inl ⟨rfl, rfl, hts⟩)))
  · have := hsub _ hm
    simp [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD,
      gcdStepsD, gcdD, timesOverD] at this
    obtain ⟨rfl, rfl, rfl, rfl, rfl⟩ := this
    match σs, hl with
    | [F, T], _ =>
      refine .inr (.inr (.inr (.inr ⟨F, T, rfl, rfl, ?_⟩)))
      subst hts; simp [Ty.subst, TSubst.mk, List.lookup, Param.subst]

/-- **The better-function row of Listings 3 and 4**, at the ranking that puts
a function before a template: at every call with a viable candidate, among
any declarations of Listing 4, one is better than all others.  Of the
listings only Listing 4 has two viable candidates at one call. -/
theorem oneBest4 {P : List (Decl S4)} (hsub : ∀ d, d ∈ P → d ∈ decls4) : OneBest (funFirst P) := by
  intro f ts ⟨c0, hc0⟩
  by_cases hO : Viable P f ts (timesOverD, [])
  · refine ⟨_, hO, fun c' hc' hne => ?_⟩
    rcases viable4 hsub hO with ⟨h1, _⟩ | ⟨h1, _⟩ | ⟨h1, _⟩ | ⟨_, rfl, rfl⟩ | ⟨_, _, h1, _⟩
    · simp [timesOverD, litD, litOp] at h1
    · simp [timesOverD, gcdStepsD] at h1
    · simp [timesOverD, gcdD] at h1
    · rcases viable4 hsub hc' with ⟨_, he⟩ | ⟨_, he⟩ | ⟨_, he⟩ | ⟨rfl, _, _⟩ | ⟨_, _, rfl, _, _⟩
      · exact absurd he (by decide)
      · exact absurd he (by decide)
      · exact absurd he (by decide)
      · exact absurd rfl hne
      · exact ⟨⟨_, _, _, _, rfl⟩, ⟨_, _, _, _, _, rfl⟩⟩
    · simp [timesOverD, timesD] at h1
  · refine ⟨c0, hc0, fun c' hc' hne => absurd ?_ hne⟩
    rcases viable4 hsub hc0 with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ |
        ⟨F, T, rfl, rfl, rfl⟩ <;>
      rcases viable4 hsub hc' with ⟨rfl, he⟩ | ⟨rfl, he⟩ | ⟨rfl, he⟩ | ⟨rfl, he, hts⟩ |
        ⟨F', T', rfl, he, hts⟩
    all_goals first
      | rfl
      | exact absurd hc0 hO
      | exact absurd hc' hO
      | exact absurd he (by decide)
      | (simp only [List.cons.injEq, and_true] at hts
         obtain ⟨rfl, rfl⟩ := hts
         rfl)

/-! ## Listings 3 and 4 -/

/-- The result types in the declarations of Listing 4: the literal operator
gives `byte`, `gcd_steps` gives `Pair`, `gcd` gives `unsigned`, the overload `times` gives `byte` at
`bit_not<byte>, byte, size_t`, and the template `times` at `F, T` gives `T`. -/
theorem returns4 {f : Name} {ts : List (Ty S4)} {τ : Ty S4} (h : Returns decls4 f ts τ) :
    (f = "operator\"\"_b" ∧ τ = tByte) ∨ (f = "gcd_steps" ∧ τ = tPair) ∨ (f = "gcd" ∧ τ = tUint) ∨
    (f = "times" ∧ ts = [tBitNot, tByte, tSize] ∧ τ = tByte) ∨
    (∃ F T, f = "times" ∧ ts = [F, T, tSize] ∧ τ = T) := by
  rcases h with ⟨ps, B, hm, hts⟩ | ⟨αs, Qs, τ₀, ps, B, σs, hm, hl, hts, hτ⟩
  · simp [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, gcdStepsD,
      gcdD, timesOverD] at hm
    rcases hm with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩
    · exact .inl ⟨rfl, rfl⟩
    · exact .inr (.inl ⟨rfl, rfl⟩)
    · exact .inr (.inr (.inl ⟨rfl, rfl⟩))
    · exact .inr (.inr (.inr (.inl ⟨rfl, hts, rfl⟩)))
  · simp [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, gcdStepsD,
      gcdD, timesOverD] at hm
    obtain ⟨⟨rfl, rfl⟩, rfl, rfl, rfl, rfl⟩ := hm
    match σs, hl with
    | [F, T], _ =>
      refine .inr (.inr (.inr (.inr ⟨F, T, rfl, ?_, ?_⟩)))
      · subst hts; simp [Ty.subst, TSubst.mk, List.lookup]
      · subst hτ; rfl

/-- **`OneType` for Listing 4.**  The overload `times` and the template
`times` at `bit_not<byte>, byte` both give `byte`. -/
theorem oneType4 : OneType decls4 := by
  intro f ts τ₁ τ₂ h1 h2
  rcases returns4 h1 with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ | ⟨F, T, rfl, rfl, rfl⟩ <;>
    rcases returns4 h2 with ⟨he, rfl⟩ | ⟨he, rfl⟩ | ⟨he, rfl⟩ | ⟨he, hts, rfl⟩ | ⟨F', T', he, hts, rfl⟩
  all_goals first
    | rfl
    | exact absurd he (by decide)
    | (simp only [List.cons.injEq, and_true] at hts
       obtain ⟨rfl, rfl⟩ := hts
       rfl)

theorem oneType3 : OneType decls3 :=
  oneType4.mono (fun _ h => List.mem_append_left _ h)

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
  simp [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, gcdStepsD,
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
  simp [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, gcdStepsD,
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

/-- `OneReq` at each template header of Listings 3 and 4. -/
theorem oneReq_headers4 {P : List (Decl S4)} (hsub : ∀ d, d ∈ P → d ∈ decls4) :
    ∀ d ∈ P, ∀ h, d.header = some h → OneReq P h.reqs := by
  intro d hd h hh
  have := hsub _ hd
  simp only [List.mem_append, List.mem_cons, List.not_mem_nil, or_false] at this
  rcases this with (rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl) | rfl
  all_goals simp [Decl.header, litD, litOp, copyConstructibleD, copyableD, hasBitFlipD, bitNotD,
    isEndoD, timesD, pairD, gcdStepsD, gcdD, timesOverD] at hh
  all_goals (subst hh; first | exact oneReq_bitNot hsub | exact oneReq_times hsub)

theorem viable1 {f : Name} {ts : List (Ty S4)} {c : Cand S4} (h : Viable listing1.decls f ts c) :
    (c = (litD, []) ∧ f = "operator\"\"_b") ∨ (c = (flipD, []) ∧ f = "flip") := by
  obtain ⟨d, σs⟩ := c
  obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, _⟩ | ⟨hd, τ, ps, B, rfl, _, -, _⟩⟩ := h <;>
    simp [Program.decls, Item.decls, litD, flipD] at hm
  rcases hm with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩
  · exact .inl ⟨rfl, rfl⟩
  · exact .inr ⟨rfl, rfl⟩

theorem oneType1 : OneType listing1.decls := by
  intro f ts τ₁ τ₂ h1 h2
  rcases h1 with ⟨_, _, hm1, _⟩ | ⟨_, _, _, _, _, _, hm1, _⟩ <;>
    rcases h2 with ⟨_, _, hm2, _⟩ | ⟨_, _, _, _, _, _, hm2, _⟩ <;>
    simp [Program.decls, Item.decls, litD, flipD] at hm1 hm2
  rcases hm1 with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ <;>
    rcases hm2 with ⟨h, he, _, _⟩ | ⟨h, he, _, _⟩ <;> first | exact h.symm | exact absurd he (by decide)


theorem oneBest1 : OneBest (funFirst listing1.decls) :=
  oneBest_of_subsingleton _ fun h1 h2 => by
    rcases viable1 h1 with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ <;>
      rcases viable1 h2 with ⟨rfl, he⟩ | ⟨rfl, he⟩ <;> first | rfl | exact absurd he (by decide)

theorem oneReq_headers1 :
    ∀ d ∈ listing1.decls, ∀ h, d.header = some h → OneReq listing1.decls h.reqs := fun d hd h hh => by
  simp [Program.decls, Item.decls] at hd
  rcases hd with rfl | rfl <;> simp [Decl.header, litD, litOp, flipD] at hh

theorem viable2 {f : Name} {ts : List (Ty S4)} {c : Cand S4} (h : Viable listing2.decls f ts c) :
    (c = (litD, []) ∧ f = "operator\"\"_b") ∨ (∃ σ, c = (flipTD, [σ]) ∧ f = "flip" ∧ ts = [σ]) := by
  obtain ⟨d, σs⟩ := c
  obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, _⟩ | ⟨hd, τ, ps, B, rfl, hl, -, hts⟩⟩ := h
  · simp [Program.decls, Item.decls, litD, copyConstructibleD, hasBitFlipD, flipTD] at hm
    obtain ⟨rfl, rfl, rfl, rfl⟩ := hm
    exact .inl ⟨rfl, rfl⟩
  · simp [Program.decls, Item.decls, litD, copyConstructibleD, hasBitFlipD, flipTD] at hm
    obtain ⟨rfl, rfl, rfl, rfl, rfl⟩ := hm
    match σs, hl with
    | [σ], _ =>
      refine .inr ⟨σ, rfl, rfl, ?_⟩
      subst hts; simp [Ty.subst, TSubst.mk, List.lookup, Param.subst]

theorem oneType2 : OneType listing2.decls := by
  intro f ts τ₁ τ₂ h1 h2
  have key : ∀ {τ}, Returns listing2.decls f ts τ →
      (f = "operator\"\"_b" ∧ τ = tByte) ∨ (f = "flip" ∧ ts = [τ]) := by
    intro τ h
    rcases h with ⟨ps, B, hm, hts⟩ | ⟨αs, Qs, τ₀, ps, B, σs, hm, hl, hts, hτ⟩
    · simp [Program.decls, Item.decls, litD, copyConstructibleD, hasBitFlipD, flipTD] at hm
      obtain ⟨rfl, rfl, rfl, rfl⟩ := hm
      exact .inl ⟨rfl, rfl⟩
    · simp [Program.decls, Item.decls, litD, copyConstructibleD, hasBitFlipD, flipTD] at hm
      obtain ⟨⟨rfl, rfl⟩, rfl, rfl, rfl, rfl⟩ := hm
      match σs, hl with
      | [σ], _ =>
        refine .inr ⟨rfl, ?_⟩
        subst hts hτ; simp [Ty.subst, TSubst.mk, List.lookup]
  rcases key h1 with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ <;> rcases key h2 with ⟨he, rfl⟩ | ⟨he, hts⟩
  · rfl
  · exact absurd he (by decide)
  · exact absurd he (by decide)
  · simpa using hts

theorem names_bitFlip2 {Q : Constr S4} (h : Names listing2.decls [.concept "HasBitFlip" [tv "T"]] Q) :
    Q ∈ [.concept "HasBitFlip" [tv "T"], .concept "copy_constructible" [tv "T"], bitFlipReq] := by
  refine names_closed (fun Q hQ => by simp at hQ; simp [hQ]) ?_ h
  intro C σs αs Qs Q hL hc hq
  simp [Program.decls, Item.decls, litD, copyConstructibleD, hasBitFlipD, flipTD] at hc hL
  rcases hc with ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ <;>
    simp at hL <;> subst hL <;> simp at hq ⊢
  rcases hq with rfl | rfl <;>
    simp [Constr.subst, Ty.substL, Ty.subst, TSubst.mk, List.lookup, Param.subst, Req.subst,
      Expr.subst]

/-- `OneReq` for the header of `flip` (Listing 2), as `oneReq_bitNot`. -/
theorem oneReq_flip2 : OneReq listing2.decls [.concept "HasBitFlip" [tv "T"]] := by
  have key : ∀ {ps : List (Param S4)} {rs : List (Req S4)},
      Names listing2.decls [.concept "HasBitFlip" [tv "T"]] (.requires ps rs) →
      ps = [val (tv "T") "a"] ∧ rs = [⟨.un .compl (var "a"), .sameAs, tv "T"⟩] := fun hn => by
    have := names_bitFlip2 hn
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


theorem oneBest2 : OneBest (funFirst listing2.decls) :=
  oneBest_of_subsingleton _ fun h1 h2 => by
    rcases viable2 h1 with ⟨rfl, rfl⟩ | ⟨σ, rfl, rfl, rfl⟩ <;>
      rcases viable2 h2 with ⟨rfl, he⟩ | ⟨σ', rfl, he, hts⟩
    · rfl
    · exact absurd he (by decide)
    · exact absurd he (by decide)
    · simp at hts; subst hts; rfl

theorem oneReq_headers2 :
    ∀ d ∈ listing2.decls, ∀ h, d.header = some h → OneReq listing2.decls h.reqs := fun d hd h hh => by
  simp [Program.decls, Item.decls] at hd
  rcases hd with rfl | rfl | rfl | rfl <;>
    simp [Decl.header, litD, litOp, copyConstructibleD, hasBitFlipD, flipTD] at hh
  subst hh; exact oneReq_flip2

theorem unique4 : Unique3 decls4 := by
  constructor
  · intro h h' O fs fs' c c' h1 h2
    simp [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, gcdStepsD,
      gcdD, timesOverD] at h1 h2
    rcases h1 with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ <;>
      rcases h2 with ⟨rfl, h2, rfl, rfl⟩ | ⟨rfl, h2, rfl, rfl⟩ <;>
      first | exact ⟨rfl, rfl, rfl⟩ | simp_all
  · intro αs αs' C Qs Qs' h1 h2
    simp [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, gcdStepsD,
      gcdD, timesOverD] at h1 h2
    rcases h1 with ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ <;>
      rcases h2 with ⟨rfl, h2, rfl⟩ | ⟨rfl, h2, rfl⟩ | ⟨rfl, h2, rfl⟩ | ⟨rfl, h2, rfl⟩ <;>
      first | exact ⟨rfl, rfl⟩ | simp_all

abbrev timesPs : List (Param S4) := [cst (tv "F") "f", val (tv "T") "x", val tSize "n"]
abbrev overPs : List (Param S4) := [val tBitNot "unused", val tByte "x", val tSize "n"]
abbrev overB : Body S4 := .ite (eq (.bin .band (var "n") (uz 1)) (uz 1)) (.un .compl (var "x")) (var "x")

/-- A pick of a template in the declarations of Listing 4 is `times` at some `F`, `T`. -/
theorem tmpl4 {f : Name} {ts : List (Ty S4)} {ps : List (Param S4)} {B : Body S4}
    {h : Header S4} {τ₀ : Ty S4} {ps₀ : List (Param S4)} {B₀ : Body S4} {σs : List (Ty S4)}
    {τ : Ty S4} (hm : Decl.func (some h) τ₀ f ps₀ B₀ ∈ decls4)
    (hi : (Decl.func (some h) τ₀ f ps₀ B₀).inst σs = some (.func none τ f ps B))
    (hts : ts = ps.map Param.ty) :
    ∃ F T, f = "times" ∧ ts = [F, T, tSize] ∧
      ps = timesPs.map (Param.subst (TSubst.mk ["F", "T"] [F, T])) ∧
      B = (Body.loop "i" "n" timesStep "x").subst (TSubst.mk ["F", "T"] [F, T]) := by
  simp [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, gcdStepsD,
      gcdD, timesOverD] at hm
  obtain ⟨rfl, rfl, rfl, rfl, rfl⟩ := hm
  simp only [Decl.inst] at hi
  split at hi
  · rename_i hl
    match σs, hl with
    | [F, T], _ =>
      simp only [Decl.subst, Option.some.injEq, Decl.func.injEq, true_and] at hi
      obtain ⟨rfl, rfl, rfl⟩ := hi
      refine ⟨F, T, rfl, ?_, rfl, rfl⟩
      subst hts
      simp [Param.subst, Ty.subst, TSubst.mk, List.lookup]
  · exact nomatch hi


/-- The overload of Listing 4, at any argument values: `~x` if `n` is odd, else `x`. -/
theorem over_value {P : List (Decl S4)} (a : Value S4) (x : BitVec 8) (n : BitVec 64) {v : Value S4}
    (hb : EBody P (bindParams overPs [a, .atom (.byte x), .atom (.size n)]) overB v) :
    v = .atom (.byte (if n.toNat % 2 = 1 then ~~~x else x)) := by
  have hodd : ((n &&& 1#64) = 1#64) ↔ n.toNat % 2 = 1 := by
    constructor
    · intro h; have := congrArg BitVec.toNat h; simpa [BitVec.toNat_and, Nat.and_one_is_mod] using this
    · intro h; apply BitVec.eq_of_toNat_eq; simpa [BitVec.toNat_and, Nat.and_one_is_mod] using h
  cases hb with
  | E_BranchTrue h0 h1 =>
    cases h0 with
    | E_Op h₁ h₂ hv =>
      cases h₁ with
      | E_Op h₃ h₄ hv' =>
        cases h₃ with
        | E_Var hl =>
          cases h₄; cases h₂
          simp [bindParams, List.lookup] at hl
          subst hl hv'
          cases h1 with
          | E_Un he hw =>
            cases he with
            | E_Var hl' =>
              simp [bindParams, List.lookup] at hl'
              subst hl'
              simp [S4, Four.binFn] at hv
              have : n.toNat % 2 = 1 := hodd.1 hv
              simp [this, hw, S4, Four.unFn]
  | E_BranchFalse h0 h2 =>
    cases h0 with
    | E_Op h₁ h₂ hv =>
      cases h₁ with
      | E_Op h₃ h₄ hv' =>
        cases h₃ with
        | E_Var hl =>
          cases h₄; cases h₂
          simp [bindParams, List.lookup] at hl
          subst hl hv'
          cases h2 with
          | E_Var hl' =>
            simp [bindParams, List.lookup] at hl'
            subst hl'
            simp [S4, Four.binFn] at hv
            have : ¬ n.toNat % 2 = 1 := fun h => hv (hodd.2 h)
            simp [this]


theorem complN_succ (k : Nat) (x : BitVec 8) : complN (k + 1) x = ~~~(complN k x) := rfl

theorem complN_mod (x : BitVec 8) : ∀ k, complN k x = if k % 2 = 1 then ~~~x else x
  | 0 => rfl
  | k + 1 => by
    rw [complN_succ, complN_mod x k]
    rcases Nat.mod_two_eq_zero_or_one k with h | h
    · have : (k + 1) % 2 = 1 := by omega
      simp [h, this]
    · have : ¬ (k + 1) % 2 = 1 := by omega
      simp [h, this]

/-- One step of the instance of `times` at `bit_not<byte>`, in any declarations
where `bit_not` is the one struct of its name: `~` of the byte before. -/
theorem bitNot_step_inv {η : Env S4} {i : Value S4} {u v : Value S4}
    (hs : EStep decls4 (("i", i) :: ("x", u) :: η)
      (timesStep.subst (TSubst.mk ["F", "T"] [tBitNot, tByte])) v) :
    ∀ x, u = .atom (.byte x) → v = .atom (.byte (~~~x)) := by
  intro x hu
  subst hu
  simp only [Step.subst, Expr.subst, Ty.subst, TSubst.mk, List.zip, List.zipWith,
    List.lookup, Expr.substL_eq] at hs
  cases hs with
  | E_Assign he =>
    cases he with
    | E_ObjUse hf hm hi ha hb =>
      simp [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, gcdStepsD,
        gcdD, timesOverD] at hm
      obtain ⟨rfl, rfl, rfl⟩ := hm
      simp [Decl.inst, Decl.subst, CallOp.subst, Option.map] at hi
      obtain ⟨rfl, rfl, rfl, rfl⟩ := hi
      cases ha with
      | cons hx ha =>
        cases ha
        cases hx with
        | E_Var hl =>
          simp [List.lookup] at hl
          subst hl
          simp [Body.subst, Expr.subst, TSubst.mk] at hb
          cases hb with
          | E_Return he =>
            cases he with
            | E_Un he hw =>
              cases he with
              | E_Var hl =>
                simp [bindParams, bindFields, Param.subst] at hl
                subst hl hw
                rfl


/-- The instance of `times` at `bit_not<byte>`, at any argument values: `~`
applied `n` times. -/
theorem inst_value (a : Value S4) (x : BitVec 8) (n : BitVec 64) {v : Value S4}
    (hb : EBody decls4 (bindParams (timesPs.map (Param.subst (TSubst.mk ["F", "T"] [tBitNot, tByte])))
      [a, .atom (.byte x), .atom (.size n)])
      ((Body.loop "i" "n" timesStep "x").subst (TSubst.mk ["F", "T"] [tBitNot, tByte])) v) :
    v = .atom (.byte (complN n.toNat x)) := by
  simp only [Body.subst] at hb
  cases hb with
  | E_Loop hn hx hs hv =>
    rename_i c w
    simp [bindParams, Param.subst, List.lookup] at hn hx
    subst hn hv
    have key : ∀ k, k ≤ n.toNat → w k = .atom (.byte (complN k x)) := by
      intro k
      induction k with
      | zero => intro _; exact hx.symm
      | succ k ih =>
        intro hk
        exact bitNot_step_inv (hs k (by simp only [Four.count]; omega)) _ (ih (by omega))
    exact key _ (by simp [Four.count])


abbrev litPs : List (Param S4) := [⟨.val, .atom .ull, "n"⟩]
abbrev litB : Body S4 := .ret (.cast (.atom .byte) (.var "n"))

/-- The definitions a call can reach in the declarations of Listing 4. -/
theorem picks4 {f : Name} {ts : List (Ty S4)} {ps : List (Param S4)} {B : Body S4}
    (h : Picks decls4 f ts ps B) :
    (f = "operator\"\"_b" ∧ ps = litPs ∧ B = litB) ∨
    (f = "gcd_steps" ∧ ps = gcdPs ∧ B = gcdStepsB) ∨
    (f = "gcd" ∧ ps = gcdPs ∧ B = gcdB) ∨
    (f = "times" ∧ ts = [tBitNot, tByte, tSize] ∧ ps = overPs ∧ B = overB) ∨
    (∃ F T, f = "times" ∧ ts = [F, T, tSize] ∧
      ps = timesPs.map (Param.subst (TSubst.mk ["F", "T"] [F, T])) ∧
      B = (Body.loop "i" "n" timesStep "x").subst (TSubst.mk ["F", "T"] [F, T])) := by
  rcases h with ⟨τ, hm, hts⟩ | ⟨h, τ₀, ps₀, B₀, σs, τ, hm, hi, hts⟩
  · simp [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, gcdStepsD,
      gcdD, timesOverD] at hm
    rcases hm with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩
    · exact .inl ⟨rfl, rfl, rfl⟩
    · exact .inr (.inl ⟨rfl, rfl, rfl⟩)
    · exact .inr (.inr (.inl ⟨rfl, rfl, rfl⟩))
    · exact .inr (.inr (.inr (.inl ⟨rfl, hts, rfl, rfl⟩)))
  · exact .inr (.inr (.inr (.inr (tmpl4 hm hi hts))))

/-- The values of the types of the parameters of the overload. -/
theorem vtys_over {P : List (Decl S4)} {vs : List (Value S4)} (h : VTys P vs [tBitNot, tByte, tSize]) :
    ∃ a x n, vs = [a, .atom (.byte x), .atom (.size n)] := by
  cases h with
  | cons _ h =>
    cases h with
    | cons hx h =>
      cases h with
      | cons hn h =>
        cases h
        obtain ⟨c, rfl, hc⟩ := vty_atom hx
        obtain ⟨d, rfl, hd⟩ := vty_atom hn
        cases c <;> cases d <;> simp_all [S4, Four.V.atom]

theorem over_inst {vs : List (Value S4)} {v₁ v₂ : Value S4}
    (hvs : VTys decls4 vs [tBitNot, tByte, tSize])
    (h1 : EBody decls4 (bindParams overPs vs) overB v₁)
    (h2 : EBody decls4 (bindParams (timesPs.map (Param.subst (TSubst.mk ["F", "T"] [tBitNot, tByte])))
      vs) ((Body.loop "i" "n" timesStep "x").subst (TSubst.mk ["F", "T"] [tBitNot, tByte])) v₂) :
    v₁ = v₂ := by
  obtain ⟨a, x, n, rfl⟩ := vtys_over hvs
  rw [over_value a x n h1, inst_value a x n h2, complN_mod]

/-- **Clause 2b for Listing 4**: the overload `times` and the instance of the
template `times` at `bit_not<byte>` give the same value at all argument
values; no other two definitions apply at one use. -/
theorem coherent4 : Coherent decls4 := by
  intro f ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ h1 h2 hne hvs hb1 hb2
  rcases picks4 h1 with ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ |
      ⟨F, T, rfl, rfl, rfl, rfl⟩ <;>
    rcases picks4 h2 with ⟨he, rfl, rfl⟩ | ⟨he, rfl, rfl⟩ | ⟨he, rfl, rfl⟩ | ⟨he, hts, rfl, rfl⟩ |
      ⟨F', T', he, hts, rfl, rfl⟩
  all_goals first
    | exact absurd rfl hne
    | exact absurd he (by decide)
    | (simp only [List.cons.injEq, and_true] at hts
       obtain ⟨rfl, rfl⟩ := hts
       first
         | exact absurd rfl hne
         | exact over_inst hvs hb1 hb2
         | exact (over_inst hvs hb2 hb1).symm)


theorem coherent3 : Coherent decls3 :=
  coherent4.mono (fun _ h => List.mem_append_left _ h)

theorem unique3 : Unique3 decls3 :=
  unique4.mono (fun _ h => List.mem_append_left _ h)

theorem unique2 : Unique3 decls2 := by
  constructor
  · intro h h' O fs fs' c c' h1 h2
    simp [litD, copyConstructibleD, hasBitFlipD, flipTD] at h1
  · intro αs αs' C Qs Qs' h1 h2
    simp [litD, copyConstructibleD, hasBitFlipD, flipTD] at h1 h2
    rcases h1 with ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ <;>
      rcases h2 with ⟨rfl, h2, rfl⟩ | ⟨rfl, h2, rfl⟩ <;>
      first | exact ⟨rfl, rfl⟩ | simp_all

/-- In Listing 2 a call reaches only instances of `flip`, one at each type. -/
theorem coherent2 : Coherent decls2 := by
  intro f ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ h1 h2 hne _ _ _
  have key : ∀ {ps : List (Param S4)} {B : Body S4}, Picks decls2 f ts ps B →
      (f = "operator\"\"_b" ∧ ps = litPs ∧ B = litB) ∨ ∃ T, f = "flip" ∧ ts = [T] ∧ ps = [val (tv "T") "x"].map (Param.subst (TSubst.mk ["T"] [T])) ∧
        B = (Body.ret (.un .compl (var "x")) : Body S4).subst (TSubst.mk ["T"] [T]) := by
    intro ps B h
    rcases h with ⟨τ, hm, _⟩ | ⟨h, τ₀, ps₀, B₀, σs, τ, hm, hi, hts⟩
    · simp [litD, copyConstructibleD, hasBitFlipD, flipTD] at hm
      obtain ⟨rfl, rfl, rfl, rfl⟩ := hm
      exact .inl ⟨rfl, rfl, rfl⟩
    · simp [litD, copyConstructibleD, hasBitFlipD, flipTD] at hm
      obtain ⟨rfl, rfl, rfl, rfl, rfl⟩ := hm
      simp only [Decl.inst] at hi
      split at hi
      · rename_i hl
        match σs, hl with
        | [T], _ =>
          simp only [Decl.subst, Option.some.injEq, Decl.func.injEq, true_and] at hi
          obtain ⟨rfl, rfl, rfl⟩ := hi
          refine .inr ⟨T, rfl, ?_, rfl, rfl⟩
          subst hts
          simp [Param.subst, Ty.subst, TSubst.mk, List.lookup]
      · exact nomatch hi
  rcases key h1 with ⟨rfl, rfl, rfl⟩ | ⟨T, rfl, rfl, rfl, rfl⟩ <;>
    rcases key h2 with ⟨he, rfl, rfl⟩ | ⟨T', he, hts, rfl, rfl⟩
  · exact absurd rfl hne
  · exact absurd he (by decide)
  · exact absurd he (by decide)
  · simp only [List.cons.injEq, and_true] at hts
    subst hts
    exact absurd rfl hne

/-- **Listing 2 is admitted**, at the ranking `funFirst`. -/
theorem listing2_admitted : listing2.admitted (funFirst listing2.decls) := by
  have hD : ∀ d ∈ listing2.decls, d.Deducible := by
    simp [Program.decls, Item.decls, Decl.Deducible, Ty.Occurs, litD, copyConstructibleD, hasBitFlipD, flipTD]
  have hR : ItemsReq [] listing2.items := by
    simp [ItemsReq, Decl.reqCalls, Constr.reqCalls, Decl.fname, litD, copyConstructibleD, hasBitFlipD, flipTD]
  refine ⟨listing2_ok, ?_, ?_, ?_, ?_, hD, hR, noSelf_of_check rfl,
    unique2, oneBest2, oneType2, oneReq_headers2, coherent2,
    coherentSq_of_shape (oneShape_of_check rfl)⟩
  rotate_left 3
  · simp [ItemsSat, Decl.Sat, Body.Sat, Expr.Sat, Expr.SatL, litD, copyConstructibleD, hasBitFlipD,
      flipTD, flipTTest]
    exact ⟨TyOK.atom, not_hasBitFlip_decls2⟩
  rotate_left 2
  · simp only [Program.decls, Item.decls]
    repeat' refine fa_cons ?_ ?_
    all_goals first
      | exact fa_nil
      | simp [Decl.Fresh, Body.Fresh, litD, copyConstructibleD, hasBitFlipD, flipTD]
  rotate_left
  · simp only [Item.tests]
    repeat' refine fa_cons ?_ ?_
    all_goals first
      | exact fa_nil
      | simp [Expr.Guarded, Expr.GuardedL, S4, flipTTest]
  simp only [Program.decls, Item.decls]
  repeat' refine fa_cons ?_ ?_
  all_goals first
    | exact fa_nil
    | simp [Decl.Cond, Body.Cond, Expr.Guarded, litD, copyConstructibleD, hasBitFlipD, flipTD, S4]

/-- **Listing 3 is admitted**, at the ranking `funFirst`: the conditions of
Table `tab:kernel-conditions` hold, the guard of `%` in `gcd_steps` by the
choice included. -/
theorem listing3_admitted : listing3.admitted (funFirst listing3.decls) := by
  have hD : ∀ d ∈ listing3.decls, d.Deducible := by
    simp [Program.decls, Item.decls, Decl.Deducible, Ty.Occurs, litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, gcdStepsD, gcdD]
  have hR : ItemsReq [] listing3.items := by
    simp [ItemsReq, Decl.reqCalls, Constr.reqCalls, Decl.fname, litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, gcdStepsD, gcdD]
  refine ⟨listing3_ok, ?_, ?_, ?_, ?_, hD, hR, noSelf_of_check rfl,
    unique3, oneBest4 (fun _ h => List.mem_append_left _ h), oneType3,
    oneReq_headers4 (fun _ h => List.mem_append_left _ h), coherent3,
    coherentSq_of_shape (oneShape_of_check rfl)⟩
  rotate_left 3
  · simp [ItemsSat, Decl.Sat, Body.Sat, Step.Sat, Expr.Sat, Expr.SatL, litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, gcdStepsD, gcdD,
      gcdTest]
  rotate_left 2
  · simp only [Program.decls, Item.decls]
    repeat' refine fa_cons ?_ ?_
    all_goals first
      | exact fa_nil
      | simp [Decl.Fresh, Body.Fresh, litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD,
          timesD, pairD, gcdStepsD, gcdD]
  rotate_left
  · simp only [Item.tests]
    repeat' refine fa_cons ?_ ?_
    all_goals first
      | exact fa_nil
      | simp [Expr.Guarded, Expr.GuardedL, S4, gcdTest]
  simp only [Program.decls, Item.decls]
  repeat' refine fa_cons ?_ ?_
  all_goals first
    | exact fa_nil
    | simp [Decl.Cond, Body.Cond, Step.Guarded, Expr.Guarded, Expr.GuardedL, guards, readOnly,
        litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, gcdStepsD, gcdD,
        S4, Four.zeroTest]

/-- **Listing 4 is admitted**, at the ranking `funFirst`. -/
theorem listing4_admitted : listing4.admitted (funFirst listing4.decls) := by
  have hD : ∀ d ∈ listing4.decls, d.Deducible := by
    simp [Program.decls, Item.decls, Decl.Deducible, Ty.Occurs, litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, gcdStepsD, gcdD, timesOverD]
  have hR : ItemsReq [] listing4.items := by
    simp [ItemsReq, Decl.reqCalls, Constr.reqCalls, Decl.fname, litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, gcdStepsD, gcdD, timesOverD]
  refine ⟨listing4_ok, ?_, ?_, ?_, ?_, hD, hR, noSelf_of_check rfl,
    unique4, oneBest4 (fun _ h => h), oneType4, oneReq_headers4 (fun _ h => h),
    coherent4,
    coherentSq_of_shape (oneShape_of_check rfl)⟩
  rotate_left 3
  · simp [ItemsSat, Decl.Sat, Body.Sat, Step.Sat, Expr.Sat, Expr.SatL, litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, gcdStepsD, gcdD,
      gcdTest, timesOverD, timesTest, listing4Test]
  rotate_left 2
  · simp only [Program.decls, Item.decls]
    repeat' refine fa_cons ?_ ?_
    all_goals first
      | exact fa_nil
      | simp [Decl.Fresh, Body.Fresh, litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD,
          timesD, pairD, gcdStepsD, gcdD, timesOverD]
  rotate_left
  · simp only [Item.tests]
    repeat' refine fa_cons ?_ ?_
    all_goals first
      | exact fa_nil
      | simp [Expr.Guarded, Expr.GuardedL, S4, gcdTest, timesTest, listing4Test]
  simp only [Program.decls, Item.decls]
  repeat' refine fa_cons ?_ ?_
  all_goals first
    | exact fa_nil
    | simp [Decl.Cond, Body.Cond, Step.Guarded, Expr.Guarded, Expr.GuardedL, guards, readOnly,
        litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, gcdStepsD, gcdD,
        timesOverD, S4, Four.zeroTest]

/-- **Listing 2**: the instance of `flip` at `byte` is total. -/
theorem flip_byte_total (vs : List (Value S4)) (hvs : VTys decls2 vs [tByte]) :
    ∃ v, EBody decls2 (bindParams [val tByte "x"] vs) (.ret (.un .compl (var "x"))) v ∧
      VTy decls2 v tByte ∧
      ∀ v', EBody decls2 (bindParams [val tByte "x"] vs) (.ret (.un .compl (var "x"))) v' → v' = v :=
  templates_total listing2 listing2_admitted (hd := (by mem : flipTD ∈ decls2))
    (σs := [tByte]) rfl (by ft) vs hvs

/-- **Listing 4**: the instance of `times` at `bit_not<byte>` is total, the
overload of `times` beside it. -/
theorem times_bitNot_total (vs : List (Value S4)) (hvs : VTys decls4 vs [tBitNot, tByte, tSize]) :
    ∃ v, EBody decls4 (bindParams [cst tBitNot "f", val tByte "x", val tSize "n"] vs)
        (.loop "i" "n" (.assign "x" (.ocall tBitNot (var "f") [var "x"])) "x") v ∧
      VTy decls4 v tByte ∧
      ∀ v', EBody decls4 (bindParams [cst tBitNot "f", val tByte "x", val tSize "n"] vs)
        (.loop "i" "n" (.assign "x" (.ocall tBitNot (var "f") [var "x"])) "x") v' → v' = v :=
  templates_total listing4 listing4_admitted (hd := (by mem : timesD ∈ decls4))
    (σs := [tBitNot, tByte]) rfl (by ft) vs hvs

/-- **Listing 4**: `gcd` is total. -/
theorem gcd_total (vs : List (Value S4)) (hvs : VTys decls4 vs [tUint, tUint]) :
    ∃ v, EBody decls4 (bindParams [val tUint "a", val tUint "b"] vs) gcdB v ∧ VTy decls4 v tUint ∧
      ∀ v', EBody decls4 (bindParams [val tUint "a", val tUint "b"] vs) gcdB v' → v' = v :=
  functions_total listing4 listing4_admitted (hd := (by mem : gcdD ∈ decls4)) vs hvs

/-- **Listing 4**: the overload `times` is total. -/
theorem times_over_total (vs : List (Value S4)) (hvs : VTys decls4 vs [tBitNot, tByte, tSize]) :
    ∃ v, EBody decls4 (bindParams overPs vs) overB v ∧ VTy decls4 v tByte ∧
      ∀ v', EBody decls4 (bindParams overPs vs) overB v' → v' = v :=
  functions_total listing4 listing4_admitted (hd := (by mem : timesOverD ∈ decls4))
    vs hvs

/-- The tests of Listings 2, 3 and 4 each have exactly one value, `true` or
`false`, among the declarations before them. -/
theorem listing2_tests : ItemsBool [] listing2.items :=
  tests_boolean listing2 listing2_admitted

theorem listing3_tests : ItemsBool [] listing3.items :=
  tests_boolean listing3 listing3_admitted

theorem listing4_tests : ItemsBool [] listing4.items :=
  tests_boolean listing4 listing4_admitted

/-! ### Programs of one function -/

theorem unique3_func {τ : Ty S4} {f : Name} {ps : List (Param S4)} {B : Body S4} :
    Unique3 [Decl.func none τ f ps B] :=
  ⟨fun h1 _ => by simp at h1, fun h1 _ => by simp at h1⟩

theorem coherent_func {τ : Ty S4} {f : Name} {ps : List (Param S4)} {B : Body S4} :
    Coherent [Decl.func none τ f ps B] := by
  intro f' ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ h1 h2 hne _ _ _
  rcases h1 with ⟨_, hm1, _⟩ | ⟨_, _, _, _, _, _, hm1, _⟩ <;>
    rcases h2 with ⟨_, hm2, _⟩ | ⟨_, _, _, _, _, _, hm2, _⟩ <;>
    simp at hm1 hm2
  obtain ⟨_, _, rfl, rfl⟩ := hm1
  obtain ⟨_, _, rfl, rfl⟩ := hm2
  exact absurd rfl hne

/-- Listing 1: no struct or concept is declared. -/
theorem unique1 : Unique3 listing1.decls :=
  ⟨fun h1 _ => by simp [Program.decls, Item.decls, litD, flipD] at h1,
   fun h1 _ => by simp [Program.decls, Item.decls, litD, flipD] at h1⟩

/-- Listing 1: the literal operator and `flip` have different names. -/
theorem coherent1 : Coherent listing1.decls := by
  intro f' ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ h1 h2 hne _ _ _
  rcases h1 with ⟨_, hm1, _⟩ | ⟨_, _, _, _, _, _, hm1, _⟩ <;>
    rcases h2 with ⟨_, hm2, _⟩ | ⟨_, _, _, _, _, _, hm2, _⟩ <;>
    simp [Program.decls, Item.decls, litD, flipD] at hm1 hm2
  rcases hm1 with ⟨_, rfl, rfl, rfl⟩ | ⟨_, rfl, rfl, rfl⟩ <;>
    rcases hm2 with ⟨_, he, rfl, rfl⟩ | ⟨_, he, rfl, rfl⟩ <;>
    first | exact absurd rfl hne | exact absurd he (by decide)

/-- **Listing 1 is admitted**, at the ranking `funFirst`. -/
theorem listing1_admitted : listing1.admitted (funFirst listing1.decls) := by
  have hD : ∀ d ∈ listing1.decls, d.Deducible := by
    simp [Program.decls, Item.decls, Decl.Deducible, litD, flipD]
  have hR : ItemsReq [] listing1.items := by
    simp [ItemsReq, Decl.reqCalls, Decl.fname, litD, flipD]
  refine ⟨listing1_ok, ?_, ?_, ?_, ?_, hD, hR, noSelf_of_check rfl,
    unique1, oneBest1, oneType1, oneReq_headers1, coherent1,
    coherentSq_of_shape (oneShape_of_check rfl)⟩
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

/-- Listing 1's `flip` is total. -/
theorem flip_total (vs : List (Value S4)) (hvs : VTys [litD, flipD] vs [tByte]) :
    ∃ v, EBody [litD, flipD] (bindParams [cref tByte "x"] vs) (.ret (.un .compl (var "x"))) v ∧
      VTy [litD, flipD] v tByte ∧
      ∀ v', EBody [litD, flipD] (bindParams [cref tByte "x"] vs) (.ret (.un .compl (var "x"))) v' →
        v' = v :=
  functions_total listing1 listing1_admitted (hd := (by mem : flipD ∈ listing1.decls))
    vs hvs

theorem oneType_func {τ : Ty S4} {f : Name} {ps : List (Param S4)} {B : Body S4} :
    OneType [Decl.func none τ f ps B] := by
  intro f' ts τ₁ τ₂ h1 h2
  rcases h1 with ⟨_, _, hm1, _⟩ | ⟨_, _, _, _, _, _, hm1, _⟩ <;>
    rcases h2 with ⟨_, _, hm2, _⟩ | ⟨_, _, _, _, _, _, hm2, _⟩ <;>
    simp at hm1 hm2
  exact hm1.1.trans hm2.1.symm

theorem oneBest_sum : OneBest (funFirst sumProg.decls) :=
  oneBest_of_subsingleton _ fun {_ _ c c'} h1 h2 => by
    obtain ⟨d, σs⟩ := c
    obtain ⟨d', σs'⟩ := c'
    rcases h1 with ⟨hm, ⟨_, _, _, rfl, rfl, _⟩ | ⟨_, _, _, _, rfl, _⟩⟩ <;>
      rcases h2 with ⟨hm', ⟨_, _, _, rfl, rfl, _⟩ | ⟨_, _, _, _, rfl, _⟩⟩ <;>
      simp [Program.decls, Item.decls, sumBelowD] at hm hm'
    obtain ⟨rfl, rfl, rfl, rfl⟩ := hm
    obtain ⟨rfl, -, rfl, rfl⟩ := hm'
    rfl

theorem oneReq_sum :
    ∀ d ∈ sumProg.decls, ∀ h, d.header = some h → OneReq sumProg.decls h.reqs := fun d hd h hh => by
  simp [Program.decls, Item.decls] at hd
  subst hd; simp [Decl.header, sumBelowD] at hh

theorem sum_admitted : sumProg.admitted (funFirst sumProg.decls) := by
  have hD : ∀ d ∈ sumProg.decls, d.Deducible := by
    simp [Program.decls, Item.decls, Decl.Deducible, sumBelowD]
  have hR : ItemsReq [] sumProg.items := by
    simp [ItemsReq, Decl.reqCalls, Decl.fname, sumBelowD]
  refine ⟨sum_ok, ?_, ?_, ?_, ?_, hD, hR, noSelf_of_check rfl,
    unique3_func, oneBest_sum, oneType_func, oneReq_sum, coherent_func,
    coherentSq_of_shape (oneShape_of_check rfl)⟩
  rotate_left 3
  · simp [ItemsSat, Decl.Sat, Body.Sat, Step.Sat, Expr.Sat, Expr.SatL, sumBelowD, sumTest]
  rotate_left 2
  · simp only [Program.decls, Item.decls]
    refine fa_cons ?_ fa_nil
    simp [Decl.Fresh, Body.Fresh, sumBelowD]
  rotate_left
  · simp only [Item.tests]
    repeat' refine fa_cons ?_ ?_
    all_goals first
      | exact fa_nil
      | simp [Expr.Guarded, Expr.GuardedL, S4, sumTest]
  simp only [Program.decls, Item.decls]
  refine fa_cons ?_ fa_nil
  simp [Decl.Cond, Body.Cond, Step.Guarded, Expr.Guarded, readOnly, sumBelowD]

/-- `sum_below` is total. -/
theorem sum_below_total (vs : List (Value S4)) (hvs : VTys [sumBelowD] vs [tSize]) :
    ∃ v, EBody [sumBelowD] (bindParams [val tSize "n"] vs)
      (.decl tSize "x" (uz 0) (.loop "i" "n" (.assign "x" (.bin .add (var "x") (var "i"))) "x")) v ∧
      VTy [sumBelowD] v tSize ∧ ∀ v', EBody [sumBelowD] (bindParams [val tSize "n"] vs)
        (.decl tSize "x" (uz 0) (.loop "i" "n" (.assign "x" (.bin .add (var "x") (var "i"))) "x")) v' →
        v' = v :=
  functions_total sumProg sum_admitted (List.Mem.head _) vs hvs

theorem listing1_tests : ItemsBool [] listing1.items :=
  tests_boolean listing1 listing1_admitted

theorem sum_tests : ItemsBool [] sumProg.items :=
  tests_boolean sumProg sum_admitted

/-! ### The predicate whose call converts to `bool` -/

theorem uniqueP : Unique3 predProg.decls := by
  constructor
  · intro h h' O fs fs' c c' h1 h2
    simp [Program.decls, Item.decls, copyConstructibleD, isPredD, isOddD, holdsD] at h1 h2
    obtain ⟨rfl, rfl, rfl, rfl⟩ := h1
    obtain ⟨rfl, -, rfl, rfl⟩ := h2
    exact ⟨rfl, rfl, rfl⟩
  · intro αs αs' C Qs Qs' h1 h2
    simp [Program.decls, Item.decls, copyConstructibleD, isPredD, isOddD, holdsD] at h1 h2
    rcases h1 with ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ <;>
      rcases h2 with ⟨rfl, h2, rfl⟩ | ⟨rfl, h2, rfl⟩ <;>
      first | exact ⟨rfl, rfl⟩ | simp_all

/-- A call reaches only instances of `holds`, one at each type of `p`. -/
theorem coherentP : Coherent predProg.decls := by
  intro f ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ h1 h2 hne _ _ _
  have key : ∀ {ps : List (Param S4)} {B : Body S4}, Picks predProg.decls f ts ps B →
      ∃ T, f = "holds" ∧ ps = [cst T "p", val tUint "x"] ∧
        B = (Body.ret (.cast tBool predCall) : Body S4).subst (TSubst.mk ["F"] [T]) ∧
        ts = [T, tUint] := by
    intro ps B h
    rcases h with ⟨τ, hm, _⟩ | ⟨h, τ₀, ps₀, B₀, σs, τ, hm, hi, hts⟩
    · simp [Program.decls, Item.decls, copyConstructibleD, isPredD, isOddD, holdsD] at hm
    · simp [Program.decls, Item.decls, copyConstructibleD, isPredD, isOddD, holdsD] at hm
      obtain ⟨rfl, rfl, rfl, rfl, rfl⟩ := hm
      simp only [Decl.inst] at hi
      split at hi
      · rename_i hl
        match σs, hl with
        | [T], _ =>
          simp only [Decl.subst, Option.some.injEq, Decl.func.injEq, true_and] at hi
          obtain ⟨rfl, rfl, rfl⟩ := hi
          refine ⟨T, rfl, ?_, rfl, ?_⟩
          · simp [Param.subst, Ty.subst, TSubst.mk, List.lookup]
          · subst hts
            simp [Param.subst, Ty.subst, TSubst.mk, List.lookup]
      · exact nomatch hi
  obtain ⟨T, rfl, rfl, rfl, rfl⟩ := key h1
  obtain ⟨T', -, rfl, rfl, hts⟩ := key h2
  simp only [List.cons.injEq, and_true] at hts
  subst hts
  exact absurd rfl hne

theorem viableP {f : Name} {ts : List (Ty S4)} {c : Cand S4} (h : Viable predProg.decls f ts c) :
    ∃ σ, c = (holdsD, [σ]) ∧ f = "holds" ∧ ts = [σ, tUint] := by
  obtain ⟨d, σs⟩ := c
  obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, _⟩ | ⟨hd, τ, ps, B, rfl, hl, -, hts⟩⟩ := h
  · simp [Program.decls, Item.decls, copyConstructibleD, isPredD, isOddD, holdsD] at hm
  · simp [Program.decls, Item.decls, copyConstructibleD, isPredD, isOddD, holdsD] at hm
    obtain ⟨rfl, rfl, rfl, rfl, rfl⟩ := hm
    match σs, hl with
    | [σ], _ =>
      refine ⟨σ, rfl, rfl, ?_⟩
      subst hts; simp [Ty.subst, TSubst.mk, List.lookup, Param.subst]

theorem oneBest_pred : OneBest (funFirst predProg.decls) :=
  oneBest_of_subsingleton _ fun h1 h2 => by
    obtain ⟨σ, rfl, rfl, rfl⟩ := viableP h1
    obtain ⟨σ', rfl, -, hts⟩ := viableP h2
    simp at hts; subst hts; rfl

theorem oneType_pred : OneType predProg.decls := by
  intro f ts τ₁ τ₂ h1 h2
  rcases h1 with ⟨_, _, hm1, _⟩ | ⟨_, _, _, _, _, _, hm1, _, _, rfl⟩ <;>
    rcases h2 with ⟨_, _, hm2, _⟩ | ⟨_, _, _, _, _, _, hm2, _, _, rfl⟩ <;>
    simp [Program.decls, Item.decls, copyConstructibleD, isPredD, isOddD, holdsD] at hm1 hm2
  obtain ⟨-, rfl, -⟩ := hm1
  obtain ⟨-, rfl, -⟩ := hm2
  rfl

/-- Under `IsPredicate<F>`, among the declarations of the program, what is
named is the concept, `copy_constructible<F>` and the `requires` of
`IsPredicate`, whose one requirement is with `convertible_to`. -/
theorem names_predProg {Q : Constr S4}
    (h : Names predProg.decls [.concept "IsPredicate" [tv "F"]] Q) :
    Q ∈ [.concept "IsPredicate" [tv "F"], .concept "copy_constructible" [tv "F"],
      .requires [cst (tv "F") "p", val tUint "a"]
        [⟨.ocall (tv "F") (var "p") [var "a"], .convertibleTo, tBool⟩]] := by
  refine names_closed (fun Q hQ => by simp at hQ; simp [hQ]) ?_ h
  intro C σs αs Qs Q hL hc hq
  simp [Program.decls, Item.decls, copyConstructibleD, isPredD, isOddD, holdsD] at hc hL
  rcases hc with ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ <;>
    simp at hL <;> subst hL <;> simp at hq ⊢
  rcases hq with rfl | rfl <;>
    simp [Constr.subst, Ty.substL, Ty.subst, TSubst.mk, List.lookup, Param.subst, Req.subst,
      Expr.subst, Expr.substL]

theorem oneReq_pred :
    ∀ d ∈ predProg.decls, ∀ h, d.header = some h → OneReq predProg.decls h.reqs := by
  intro d hd h hh
  simp [Program.decls, Item.decls] at hd
  rcases hd with rfl | rfl | rfl | rfl <;>
    simp [Decl.header, copyConstructibleD, isPredD, isOddD, holdsD] at hh
  subst hh
  have key : ∀ {ps : List (Param S4)} {rs : List (Req S4)},
      Names predProg.decls [.concept "IsPredicate" [tv "F"]] (.requires ps rs) →
      rs = [⟨.ocall (tv "F") (var "p") [var "a"], .convertibleTo, tBool⟩] := fun hn => by
    have := names_predProg hn
    simp at this
    exact this.2
  refine ⟨?_, ?_, ?_, ?_, ?_⟩
  · intro ps ps' rs rs' r r' τ τ' hn hr _ _ _ _ _ _
    rw [key hn] at hr; simp at hr
  · intro ps rs u a τ b₁ b hn hr _ _
    rw [key hn] at hr; simp at hr
  · intro ps rs o a a' τ b₁ b₂ b hn hr _ _
    rw [key hn] at hr; simp at hr
  · intro ps rs f ts es τ τ' hn hr _
    rw [key hn] at hr; simp at hr
  · intro ps rs σ a es τ τ' ts hn hr _ _
    rw [key hn] at hr; simp at hr

theorem pred_admitted : predProg.admitted (funFirst predProg.decls) := by
  have hD : ∀ d ∈ predProg.decls, d.Deducible := by
    simp [Program.decls, Item.decls, Decl.Deducible, Ty.Occurs, copyConstructibleD, isPredD, isOddD, holdsD]
  have hR : ItemsReq [] predProg.items := by
    simp [ItemsReq, Decl.reqCalls, Constr.reqCalls, Decl.fname, copyConstructibleD, isPredD, isOddD, holdsD]
  refine ⟨pred_ok, ?_, ?_, ?_, ?_, hD, hR, noSelf_of_check rfl,
    uniqueP, oneBest_pred, oneType_pred, oneReq_pred, coherentP,
    coherentSq_of_shape (oneShape_of_check rfl)⟩
  rotate_left 3
  · simp [ItemsSat, Decl.Sat, Body.Sat, Expr.Sat, Expr.SatL, copyConstructibleD, isPredD, isOddD,
      holdsD, predTest]
  rotate_left 2
  · simp only [Program.decls, Item.decls]
    repeat' refine fa_cons ?_ ?_
    all_goals first
      | exact fa_nil
      | simp [Decl.Fresh, Body.Fresh, copyConstructibleD, isPredD, isOddD, holdsD]
  rotate_left
  · simp only [Item.tests]
    repeat' refine fa_cons ?_ ?_
    all_goals first
      | exact fa_nil
      | simp [Expr.Guarded, Expr.GuardedL, S4, predTest]
  simp only [Program.decls, Item.decls]
  repeat' refine fa_cons ?_ ?_
  all_goals first
    | exact fa_nil
    | simp [Decl.Cond, Body.Cond, Expr.Guarded, Expr.GuardedL, copyConstructibleD,
        isPredD, isOddD, holdsD, S4]

/-- The instance of `holds` at `IsOdd` is total. -/
theorem holds_isOdd_total (vs : List (Value S4)) (hvs : VTys predProg.decls vs [tIsOdd, tUint]) :
    ∃ v, EBody predProg.decls (bindParams [cst tIsOdd "p", val tUint "x"] vs)
        (.ret (.cast tBool (.ocall tIsOdd (var "p") [var "x"]))) v ∧
      VTy predProg.decls v tBool ∧
      ∀ v', EBody predProg.decls (bindParams [cst tIsOdd "p", val tUint "x"] vs)
        (.ret (.cast tBool (.ocall tIsOdd (var "p") [var "x"]))) v' → v' = v :=
  templates_total predProg pred_admitted
    (hd := (by mem : holdsD ∈ predProg.decls)) (σs := [tIsOdd]) rfl (by ft) vs hvs

theorem pred_tests : ItemsBool [] predProg.items :=
  tests_boolean predProg pred_admitted

/-! ### Conversions to and from `int`: no declarations -/

theorem uniqueI : Unique3 intProg.decls :=
  ⟨fun h1 _ => by simp [Program.decls, Item.decls] at h1,
   fun h1 _ => by simp [Program.decls, Item.decls] at h1⟩

theorem coherentI : Coherent intProg.decls := by
  intro f ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ h1 _ _ _ _ _
  rcases h1 with ⟨τ, hm, _⟩ | ⟨h, τ₀, ps₀, B₀, σs, τ, hm, _, _⟩ <;>
    simp [Program.decls, Item.decls] at hm

theorem oneBest_int : OneBest (funFirst intProg.decls) := by
  rintro _ _ ⟨_, hm, _⟩
  simp [Program.decls, Item.decls] at hm

theorem oneType_int : OneType intProg.decls := by
  intro f ts τ₁ τ₂ h1 _
  rcases h1 with ⟨_, _, hm, _⟩ | ⟨_, _, _, _, _, _, hm, _⟩ <;> simp [Program.decls, Item.decls] at hm

theorem oneReq_int :
    ∀ d ∈ intProg.decls, ∀ h, d.header = some h → OneReq intProg.decls h.reqs := fun d hd => by
  simp [Program.decls, Item.decls] at hd

theorem int_admitted : intProg.admitted (funFirst intProg.decls) := by
  have hD : ∀ d ∈ intProg.decls, d.Deducible := by
    simp [Program.decls, Item.decls, Decl.Deducible]
  have hR : ItemsReq [] intProg.items := by
    simp [ItemsReq]
  refine ⟨int_ok, ?_, ?_, ?_, ?_, hD, hR, noSelf_of_check rfl,
    uniqueI, oneBest_int, oneType_int, oneReq_int, coherentI,
    coherentSq_of_shape (oneShape_of_check rfl)⟩
  · simp [Program.decls, Item.decls]
  · simp [Item.tests, Expr.Guarded]
  · simp [Program.decls, Item.decls]
  · simp [ItemsSat, Expr.Sat]

theorem int_tests : ItemsBool [] intProg.items :=
  tests_boolean intProg int_admitted

/-! ### Programs that are not admitted -/

theorem selfInit_not_admitted (R : Ranking selfInitProg.decls) : ¬ selfInitProg.admitted R := by
  intro h
  have := h.fresh selfInitD (List.Mem.head _)
  simp [selfInitD, Decl.Fresh, Body.Fresh] at this

/-- **The condition refuses it**: `U` occurs in no parameter type of `g`. -/
theorem undeducible_not_admitted (R : Ranking undProg.decls) : ¬ undProg.admitted R := by
  intro h
  have := h.deducible gUndD (List.Mem.head _)
  simp [gUndD, Decl.Deducible, Ty.Occurs] at this

/-! ### Not admitted: two definitions that differ at a converted literal

`conversion_differs.cpp`:
```
constexpr int f(unsigned x) { return 1; }
constexpr int f(int x) { return 2; }
static_assert(f(0) == 2);
```
Both definitions are viable at `f(0)`, `f(unsigned)` by the integral
conversion of the literal ([conv.integral]/1, [over.best.ics.general]/6); the
standard takes `f(int)`, an exact match, over it ([over.ics.rank]/3), and the
test holds.  The resolved program annotates the call at `int`, the type of
the literal (`litConv_call`).  No argument types are accepted exactly by
both definitions, so `Coherent` compares them nowhere (`litConv_coherent`),
and every other row holds (`litConv_unique`, `litConv_oneBest`, ...).  At
`0`, which `unsigned` represents, `f(int)` gives `2` and `f(unsigned)` `1`:
`coherentSq` refuses the program (`litConv_not_admitted`). -/

def fUnsD : Decl S4 := .func none tInt "f" [val tUint "x"] (.ret (i32 1))
def fIntD : Decl S4 := .func none tInt "f" [val tInt "x"] (.ret (i32 2))
abbrev litConvTest : Test S4 := eq (.call "f" [tInt] [i32 0]) (i32 2)
abbrev litConvProg : Program S4 := ⟨[.decl fUnsD, .decl fIntD, .test litConvTest]⟩

theorem litConv_ok : litConvProg.ok := by
  items
  · ft
  · ft
  · unfold TestOK
    exact .T_Op rfl (.T_Call (ps := [val tInt "x"]) (B := .ret (i32 2))
      (List.Mem.tail _ (List.Mem.head _)) rfl (.cons (.T_Const rfl) .nil)) (.T_Const rfl)

/-- The rules give the call `f(0)` the value `2` of `f(int)`, the standard's. -/
theorem litConv_call (v : Value S4) :
    Eval litConvProg.decls [] (.call "f" [tInt] [i32 0]) v ↔ v = .atom (.int 2) := by
  constructor
  · intro h
    cases h with
    | E_Call hm hts _ hb =>
      simp [Program.decls, Item.decls, fUnsD, fIntD] at hm
      rcases hm with ⟨-, rfl, rfl⟩ | ⟨-, rfl, rfl⟩
      · simp at hts
      · cases hb with
        | E_Return he => cases he; rfl
    | E_Use hm => simp [Program.decls, Item.decls, fUnsD, fIntD] at hm
  · rintro rfl
    exact .E_Call (τ := tInt) (ps := [val tInt "x"]) (B := .ret (i32 2))
      (List.Mem.tail _ (List.Mem.head _)) rfl (.cons .E_Const .nil) (.E_Return .E_Const)

theorem litConv_holds : litConvProg.holds := by
  items
  · unfold TestHolds
    exact .E_Op ((litConv_call _).2 rfl) .E_Const (by decide)

theorem litConv_unique : Unique3 litConvProg.decls :=
  ⟨fun h1 _ => by simp [Program.decls, Item.decls, fUnsD, fIntD] at h1,
   fun h1 _ => by simp [Program.decls, Item.decls, fUnsD, fIntD] at h1⟩

/-- The two definitions accept no argument types exactly alike. -/
theorem litConv_coherent : Coherent litConvProg.decls := by
  intro f' ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ h1 h2 hne _ _ _
  rcases h1 with ⟨_, hm1, h1⟩ | ⟨_, _, _, _, _, _, hm1, _⟩ <;>
    rcases h2 with ⟨_, hm2, h2⟩ | ⟨_, _, _, _, _, _, hm2, _⟩ <;>
    simp [Program.decls, Item.decls, fUnsD, fIntD] at hm1 hm2
  rcases hm1 with ⟨_, rfl, rfl, rfl⟩ | ⟨_, rfl, rfl, rfl⟩ <;>
    rcases hm2 with ⟨_, _, rfl, rfl⟩ | ⟨_, _, rfl, rfl⟩ <;>
    first | exact absurd rfl hne | (subst h1; simp at h2)

theorem litConv_oneType : OneType litConvProg.decls := by
  intro f ts τ₁ τ₂ h1 h2
  rcases h1 with ⟨_, _, hm1, _⟩ | ⟨_, _, _, _, _, _, hm1, _⟩ <;>
    rcases h2 with ⟨_, _, hm2, _⟩ | ⟨_, _, _, _, _, _, hm2, _⟩ <;>
    simp [Program.decls, Item.decls, fUnsD, fIntD] at hm1 hm2
  rcases hm1 with ⟨rfl, -⟩ | ⟨rfl, -⟩ <;> rcases hm2 with ⟨rfl, -⟩ | ⟨rfl, -⟩ <;> rfl

/-- At `int` only `f(int)` is viable. -/
theorem litConv_viable {f : Name} {ts : List (Ty S4)} {c : Cand S4}
    (h : Viable litConvProg.decls f ts c) :
    (c = (fUnsD, []) ∧ ts = [tUint]) ∨ (c = (fIntD, []) ∧ ts = [tInt]) := by
  obtain ⟨d, σs⟩ := c
  obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, hts⟩ | ⟨hd, τ, ps, B, rfl, _⟩⟩ := h
  · simp [Program.decls, Item.decls, fUnsD, fIntD] at hm
    rcases hm with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩
    · exact .inl ⟨rfl, hts⟩
    · exact .inr ⟨rfl, hts⟩
  · simp [Program.decls, Item.decls, fUnsD, fIntD] at hm

theorem litConv_oneBest : OneBest (funFirst litConvProg.decls) :=
  oneBest_of_subsingleton _ fun h1 h2 => by
    rcases litConv_viable h1 with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ <;>
      rcases litConv_viable h2 with ⟨rfl, h⟩ | ⟨rfl, h⟩ <;> first | rfl | simp at h

theorem litConv_oneReq :
    ∀ d ∈ litConvProg.decls, ∀ h, d.header = some h → OneReq litConvProg.decls h.reqs := by
  intro d hd h hh
  simp [Program.decls, Item.decls] at hd
  rcases hd with rfl | rfl <;> simp [Decl.header, fUnsD, fIntD] at hh

theorem litConv_not_sq : ¬ CoherentSq litConvProg.decls := by
  intro hC
  have := (hC (f := "f") (θ₁ := []) (θ₂ := []) (.inl ⟨List.Mem.tail _ (List.Mem.head _), rfl⟩)
    (.inl ⟨List.Mem.head _, rfl⟩) (.cons (.inr ⟨.int, .uint, rfl, rfl, .inl ⟨rfl, by decide, rfl⟩⟩) .nil)
    (by simp [Ty.subst])).2 (vs := [.atom (.int 0)]) (.cons (.atom rfl) .nil)
    ⟨⟨.uint 0, rfl, rfl⟩, trivial⟩ (.E_Return .E_Const) (.E_Return .E_Const)
  simp [Value.conv, S4, Four.castFn, Four.V.toInt] at this

/-- **The condition refuses it**, at every ranking. -/
theorem litConv_not_admitted (R : Ranking litConvProg.decls) : ¬ litConvProg.admitted R :=
  fun h => litConv_not_sq h.coherentSq

/-! ### Not admitted: two definitions that differ at a literal that fits `bool`

`conversion_promotion.cpp`:
```
constexpr int h(bool x) { return 1; }
constexpr int h(int x) { return 2; }
static_assert(h(true) == 1);
```
At `h(true)` the standard takes `h(bool)`, an exact match, and `h(int)` is
viable by the promotion ([conv.prom]/6), which no literal of type `int`
makes.  At `h(1)`, though, `h(bool)` is viable too ([conv.bool]), and there
`h(int)` gives `2` and `h(bool)`, at `true`, `1`: `coherentSq` refuses the
program (`promDiff_not_admitted`). -/

def hBoolD : Decl S4 := .func none tInt "h" [val tBool "x"] (.ret (i32 1))
def hIntD : Decl S4 := .func none tInt "h" [val tInt "x"] (.ret (i32 2))
abbrev promDiffProg : Program S4 :=
  ⟨[.decl hBoolD, .decl hIntD, .test (eq (.call "h" [tBool] [.const (.bool true)]) (i32 1))]⟩

theorem promDiff_not_sq : ¬ CoherentSq promDiffProg.decls := by
  intro hC
  have := (hC (f := "h") (θ₁ := []) (θ₂ := []) (.inl ⟨List.Mem.tail _ (List.Mem.head _), rfl⟩)
    (.inl ⟨List.Mem.head _, rfl⟩) (.cons (.inr ⟨.int, .bool, rfl, rfl, .inl ⟨rfl, by decide, rfl⟩⟩) .nil)
    (by simp [Ty.subst])).2 (vs := [.atom (.int 1)]) (.cons (.atom rfl) .nil)
    ⟨⟨.bool true, rfl, by decide⟩, trivial⟩ (.E_Return .E_Const) (.E_Return .E_Const)
  simp [Value.conv, S4, Four.castFn, Four.V.toInt] at this

/-- **The condition refuses it**, at every ranking. -/
theorem promDiff_not_admitted (R : Ranking promDiffProg.decls) : ¬ promDiffProg.admitted R :=
  fun h => promDiff_not_sq h.coherentSq

/-! ### Admitted: two definitions that agree at the shared values

`conversion_agrees.cpp`:
```
constexpr unsigned clamp(unsigned x) { return x; }
constexpr int clamp(int x) { return x < 0 ? 0 : x; }
static_assert(clamp(7) == 7);
static_assert(clamp(7u) == 7u);
```
At every `int` that `unsigned` represents, `clamp(int)` gives it back, and so
does `clamp(unsigned)` at it converted; the conversion of the results, `int`
to `unsigned`, is injective (`Four.convInj_iff`).  The square commutes
(`clamp_sq`) and the program is admitted (`clamp_admitted`).  Below zero
only `clamp(int)` applies, and gives `0`, which `clamp(unsigned)` at the
converted value would not. -/

def clampUD : Decl S4 := .func none tUint "clamp" [val tUint "x"] (.ret (var "x"))
def clampID : Decl S4 :=
  .func none tInt "clamp" [val tInt "x"] (.ret (.cond (.bin .lt (var "x") (i32 0)) (i32 0) (var "x")))
abbrev clampProg : Program S4 :=
  ⟨[.decl clampUD, .decl clampID, .test (eq (.call "clamp" [tInt] [i32 7]) (i32 7)),
    .test (eq (.call "clamp" [tUint] [u32 7]) (u32 7))]⟩

theorem clamp_ok : clampProg.ok := by
  items
  · ft
  · ft
  · unfold TestOK
    exact .T_Op rfl (.T_Call (ps := [val tInt "x"])
      (B := .ret (.cond (.bin .lt (var "x") (i32 0)) (i32 0) (var "x")))
      (List.Mem.tail _ (List.Mem.head _)) rfl (.cons (.T_Const rfl) .nil)) (.T_Const rfl)
  · unfold TestOK
    exact .T_Op rfl (.T_Call (ps := [val tUint "x"]) (B := .ret (var "x"))
      (List.Mem.head _) rfl (.cons (.T_Const rfl) .nil)) (.T_Const rfl)

theorem clamp_holds : clampProg.holds := by
  items
  · unfold TestHolds
    exact .E_Op (.E_Call (τ := tInt) (ps := [val tInt "x"])
      (B := .ret (.cond (.bin .lt (var "x") (i32 0)) (i32 0) (var "x")))
      (List.Mem.tail _ (List.Mem.head _)) rfl (.cons .E_Const .nil)
      (.E_Return (.E_False (.E_Op (.E_Var rfl) .E_Const (by decide)) (.E_Var rfl))))
      .E_Const (by decide)
  · unfold TestHolds
    exact .E_Op (.E_Call (τ := tUint) (ps := [val tUint "x"]) (B := .ret (var "x"))
      (List.Mem.head _) rfl (.cons .E_Const .nil) (.E_Return (.E_Var rfl))) .E_Const (by decide)

theorem clamp_unique : Unique3 clampProg.decls :=
  ⟨fun h1 _ => by simp [Program.decls, Item.decls, clampUD, clampID] at h1,
   fun h1 _ => by simp [Program.decls, Item.decls, clampUD, clampID] at h1⟩

theorem clamp_coherent : Coherent clampProg.decls := by
  intro f' ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ h1 h2 hne _ _ _
  rcases h1 with ⟨_, hm1, h1⟩ | ⟨_, _, _, _, _, _, hm1, _⟩ <;>
    rcases h2 with ⟨_, hm2, h2⟩ | ⟨_, _, _, _, _, _, hm2, _⟩ <;>
    simp [Program.decls, Item.decls, clampUD, clampID] at hm1 hm2
  rcases hm1 with ⟨_, rfl, rfl, rfl⟩ | ⟨_, rfl, rfl, rfl⟩ <;>
    rcases hm2 with ⟨_, _, rfl, rfl⟩ | ⟨_, _, rfl, rfl⟩ <;>
    first | exact absurd rfl hne | (subst h1; simp at h2)

theorem clamp_oneType : OneType clampProg.decls := by
  intro f ts τ₁ τ₂ h1 h2
  rcases h1 with ⟨_, _, hm1, h1⟩ | ⟨_, _, _, _, _, _, hm1, _⟩ <;>
    rcases h2 with ⟨_, _, hm2, h2⟩ | ⟨_, _, _, _, _, _, hm2, _⟩ <;>
    simp [Program.decls, Item.decls, clampUD, clampID] at hm1 hm2
  rcases hm1 with ⟨rfl, -, rfl, -⟩ | ⟨rfl, -, rfl, -⟩ <;>
    rcases hm2 with ⟨rfl, -, rfl, -⟩ | ⟨rfl, -, rfl, -⟩ <;> first | rfl | (subst h1; simp at h2)

theorem clamp_viable {f : Name} {ts : List (Ty S4)} {c : Cand S4}
    (h : Viable clampProg.decls f ts c) :
    (c = (clampUD, []) ∧ ts = [tUint]) ∨ (c = (clampID, []) ∧ ts = [tInt]) := by
  obtain ⟨d, σs⟩ := c
  obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, hts⟩ | ⟨hd, τ, ps, B, rfl, _⟩⟩ := h
  · simp [Program.decls, Item.decls, clampUD, clampID] at hm
    rcases hm with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩
    · exact .inl ⟨rfl, hts⟩
    · exact .inr ⟨rfl, hts⟩
  · simp [Program.decls, Item.decls, clampUD, clampID] at hm

theorem clamp_oneBest : OneBest (funFirst clampProg.decls) :=
  oneBest_of_subsingleton _ fun h1 h2 => by
    rcases clamp_viable h1 with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ <;>
      rcases clamp_viable h2 with ⟨rfl, h⟩ | ⟨rfl, h⟩ <;> first | rfl | simp at h

theorem clamp_oneReq :
    ∀ d ∈ clampProg.decls, ∀ h, d.header = some h → OneReq clampProg.decls h.reqs := by
  intro d hd h hh
  simp [Program.decls, Item.decls] at hd
  rcases hd with rfl | rfl <;> simp [Decl.header, clampUD, clampID] at hh

/-- **The square commutes**: `clamp(int)` at an `int` that `unsigned`
represents, converted to `unsigned`, is `clamp(unsigned)` at it converted. -/
theorem clamp_sq : CoherentSq clampProg.decls := by
  intro f θ₁ ps₁ τ₁ B₁ θ₂ ps₂ τ₂ B₂ h1 h2 hr hne
  rcases h1 with ⟨hm1, rfl⟩ | ⟨_, _, _, _, _, hm1, _⟩ <;>
    rcases h2 with ⟨hm2, rfl⟩ | ⟨_, _, _, _, _, hm2, _⟩ <;>
    simp [Program.decls, Item.decls, clampUD, clampID] at hm1 hm2
  rcases hm1 with ⟨rfl, -, rfl, rfl⟩ | ⟨rfl, -, rfl, rfl⟩ <;>
    rcases hm2 with ⟨rfl, -, rfl, rfl⟩ | ⟨rfl, -, rfl, rfl⟩
  · exact absurd rfl hne
  · cases hr with
    | cons h _ =>
      rcases h with h | ⟨a, b, ha, hb, hc⟩
      · simp [Ty.subst] at h
      · simp only [Ty.subst, Ty.atom.injEq] at ha hb
        subst ha hb
        rcases hc with ⟨h, -, -⟩ | hw
        · simp [S4] at h
        · simp [Four.widens_iff, Four.A.widensTo] at hw
  · refine ⟨.inr ⟨.int, .uint, rfl, rfl, rfl, rfl, Four.inj_of_width rfl rfl (by decide)⟩,
      fun {vs v₁ v₂} hv hrep e1 e2 => ?_⟩
    cases hv with
    | cons hv hn =>
      cases hn
      cases hv with
      | atom hc =>
        rename_i c
        cases c <;> simp [S4, Four.V.atom] at hc
        rename_i x
        obtain ⟨⟨w, hw, hwx⟩, -⟩ := hrep
        have hpos : 0 ≤ x.toInt := by
          cases w <;> simp [S4, Four.V.atom] at hw
          simp [Four.V.toInt, Four.V.toNat] at hwx
          omega
        cases e2 with
        | E_Return he' =>
          cases he' with
          | E_Var hl' =>
            simp [bindParams, convs, Ty.subst] at hl'
            subst hl'
            cases e1 with
            | E_Return he =>
              cases he with
              | E_True h0 _ =>
                cases h0 with
                | E_Op h1 h2 hw =>
                  cases h1 with
                  | E_Var hl =>
                    cases h2
                    simp [bindParams] at hl
                    subst hl
                    simp [S4, Four.binFn, BitVec.slt_iff_toInt_lt] at hw
                    omega
              | E_False _ h2 =>
                cases h2 with
                | E_Var hl =>
                  simp [bindParams] at hl
                  subst hl
                  rfl
  · exact absurd rfl hne

theorem clamp_admitted : clampProg.admitted (funFirst clampProg.decls) := by
  refine ⟨clamp_ok, ?_, ?_, ?_, ?_, ?_, ?_, noSelf_of_check rfl, clamp_unique,
    clamp_oneBest, clamp_oneType, clamp_oneReq, clamp_coherent, clamp_sq⟩
  · simp [Program.decls, Item.decls, Decl.Cond, Body.Cond, Expr.Guarded, clampUD, clampID]
  · simp [Item.tests, Expr.Guarded, Expr.GuardedL]
  · simp [Program.decls, Item.decls, Decl.Fresh, Body.Fresh, clampUD, clampID]
  · simp [ItemsSat, Decl.Sat, Body.Sat, Expr.Sat, Expr.SatL, clampUD, clampID]
  · simp [Program.decls, Item.decls, Decl.Deducible, clampUD, clampID]
  · simp [ItemsReq, Decl.reqCalls, Decl.fname, clampUD, clampID]

/-! ### Not admitted: two definitions that differ along a widened value

`conversion_variable_differs.cpp`, with `size_t` for `unsigned long` (both
of 64 bits here):
```
constexpr unsigned twice(unsigned x) { return x + x; }
constexpr size_t twice(size_t x) { return x + x; }
constexpr size_t g(unsigned x) { return twice(x); }
static_assert(g(3u) == 6uz);
```
`size_t` represents every value of `unsigned` (`Four.widens_iff`), so a value
of `unsigned` may stand at `twice(size_t)` ([dcl.init.list]/7.4), and the
two definitions are related by the square at every value of `unsigned`.  At
`g(x)` the standard selects `twice(unsigned)`, an exact match, and converts
its result to `size_t` at the `return` (`static_cast`, `Typed.T_Widen`).
At `4294967295` the one gives `4294967294`, wrapped modulo `2^32`, and the
other `8589934590` (`Four.add_widen_no` for `+` itself): `coherentSq`
refuses the program (`twice_not_admitted`), while the static rules and
`Coherent`, at equal argument types, hold (`twice_ok`, `twice_coherent`). -/

def twiceUD : Decl S4 :=
  .func none tUint "twice" [val tUint "x"] (.ret (.bin .add (var "x") (var "x")))
def twiceSD : Decl S4 :=
  .func none tSize "twice" [val tSize "x"] (.ret (.bin .add (var "x") (var "x")))
def twiceGD : Decl S4 :=
  .func none tSize "g" [val tUint "x"] (.ret (.cast tSize (.call "twice" [tUint] [var "x"])))
abbrev twiceProg : Program S4 :=
  ⟨[.decl twiceUD, .decl twiceSD, .decl twiceGD,
    .test (eq (.call "g" [tUint] [u32 3]) (uz 6))]⟩

theorem twice_ok : twiceProg.ok := by
  items
  · ft
  · ft
  · refine .D_Fun (fun p hp => by simp at hp; subst hp; exact .atom) .atom ?_
    exact .T_Return (.T_Widen (.T_Call (ps := [val tUint "x"])
      (B := .ret (.bin .add (var "x") (var "x"))) (List.Mem.head _) rfl
      (.cons (.T_Var rfl) .nil)) (Four.widens_iff.2 rfl))
  · unfold TestOK
    exact .T_Op rfl (.T_Call (ps := [val tUint "x"])
      (B := .ret (.cast tSize (.call "twice" [tUint] [var "x"])))
      (List.Mem.tail _ (List.Mem.tail _ (List.Mem.head _))) rfl (.cons (.T_Const rfl) .nil))
      (.T_Const rfl)

theorem twice_coherent : Coherent twiceProg.decls := by
  intro f' ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ h1 h2 hne _ _ _
  rcases h1 with ⟨_, hm1, h1⟩ | ⟨_, _, _, _, _, _, hm1, _⟩ <;>
    rcases h2 with ⟨_, hm2, h2⟩ | ⟨_, _, _, _, _, _, hm2, _⟩ <;>
    simp [Program.decls, Item.decls, twiceUD, twiceSD, twiceGD] at hm1 hm2
  rcases hm1 with ⟨_, rfl, rfl, rfl⟩ | ⟨_, rfl, rfl, rfl⟩ | ⟨_, rfl, rfl, rfl⟩ <;>
    rcases hm2 with ⟨_, hf, rfl, rfl⟩ | ⟨_, hf, rfl, rfl⟩ | ⟨_, hf, rfl, rfl⟩ <;>
    first | exact absurd rfl hne | exact absurd hf (by decide) | (subst h1; simp at h2)

theorem twice_not_sq : ¬ CoherentSq twiceProg.decls := by
  intro hC
  have := (hC (f := "twice") (θ₁ := []) (θ₂ := []) (.inl ⟨List.Mem.head _, rfl⟩)
    (.inl ⟨List.Mem.tail _ (List.Mem.head _), rfl⟩)
    (.cons (.inr ⟨.uint, .size, rfl, rfl, .inr (Four.widens_iff.2 rfl)⟩) .nil)
    (by simp [Ty.subst])).2 (vs := [.atom (.uint 4294967295)]) (.cons (.atom rfl) .nil)
    ⟨(Four.rep_iff rfl rfl).2 (by decide), trivial⟩
    (.E_Return (.E_Op (.E_Var rfl) (.E_Var rfl) rfl))
    (.E_Return (.E_Op (.E_Var rfl) (.E_Var rfl) rfl))
  simp [Value.conv, S4, Four.castFn, Four.binFn, Four.V.toInt, Four.V.toNat] at this

/-- **The condition refuses it**, at every ranking. -/
theorem twice_not_admitted (R : Ranking twiceProg.decls) : ¬ twiceProg.admitted R :=
  fun h => twice_not_sq h.coherentSq

/-! ### A narrowing conversion of a value has no reading

`conversion_variable_narrows.cpp`: `g(int x) { return id(x); }` with
`id(unsigned)`.  The standard converts `x` modulo `2^32`
([dcl.init.general]/16.9, [conv.integral]/3); the conversion narrows, since
`unsigned` represents no value of `int` below zero ([dcl.init.list]/7.4).
FJlt writes such a conversion only as a cast; `Typed.T_Widen` does not apply
(`narrow_int_uint`). -/

theorem narrow_int_uint : ¬ S4.Widens .int .uint := fun h => by
  simp [Four.widens_iff, Four.A.widensTo] at h

/-! ### Admitted: two definitions that agree along every widened value

`conversion_variable_agrees.cpp`, with `size_t` for `unsigned long`:
```
constexpr unsigned low(unsigned x) { return x & 255u; }
constexpr size_t low(size_t x) { return x & 255uz; }
constexpr size_t g(unsigned x) { return low(x); }
static_assert(g(511u) == 255uz);
static_assert(g(4294967295u) == 255uz);
```
`&` commutes with widening at all values (`Four.band_all`), and the
conversion of the results, `unsigned` to `size_t`, is injective: the square
commutes (`low_sq`) and the program is admitted (`low_admitted`).  The
reverse, `size_t` to `unsigned`, narrows, and is compared nowhere.  A call
`low(b)` at a `bool` would be ill-formed, two conversions of one rank
([over.ics.rank]/4, [over.match.best.general]/3). -/

def lowUD : Decl S4 := .func none tUint "low" [val tUint "x"] (.ret (.bin .band (var "x") (u32 255)))
def lowSD : Decl S4 := .func none tSize "low" [val tSize "x"] (.ret (.bin .band (var "x") (uz 255)))
def lowGD : Decl S4 :=
  .func none tSize "g" [val tUint "x"] (.ret (.cast tSize (.call "low" [tUint] [var "x"])))
abbrev lowTest (n m : Nat) : Test S4 := eq (.call "g" [tUint] [u32 n]) (uz m)
abbrev lowProg : Program S4 :=
  ⟨[.decl lowUD, .decl lowSD, .decl lowGD, .test (lowTest 511 255),
    .test (lowTest 4294967295 255)]⟩

theorem low_ok : lowProg.ok := by
  items
  · ft
  · ft
  · refine .D_Fun (fun p hp => by simp at hp; subst hp; exact .atom) .atom ?_
    exact .T_Return (.T_Widen (.T_Call (ps := [val tUint "x"])
      (B := .ret (.bin .band (var "x") (u32 255))) (List.Mem.head _) rfl
      (.cons (.T_Var rfl) .nil)) (Four.widens_iff.2 rfl))
  all_goals
    unfold TestOK
    exact .T_Op rfl (.T_Call (ps := [val tUint "x"])
      (B := .ret (.cast tSize (.call "low" [tUint] [var "x"])))
      (List.Mem.tail _ (List.Mem.tail _ (List.Mem.head _))) rfl (.cons (.T_Const rfl) .nil))
      (.T_Const rfl)

theorem low_holds : lowProg.holds := by
  items
  all_goals
    unfold TestHolds
    exact .E_Op (.E_Call (τ := tSize) (ps := [val tUint "x"])
      (B := .ret (.cast tSize (.call "low" [tUint] [var "x"])))
      (List.Mem.tail _ (List.Mem.tail _ (List.Mem.head _))) rfl (.cons .E_Const .nil)
      (.E_Return (.E_Cast (.E_Call (τ := tUint) (ps := [val tUint "x"])
        (B := .ret (.bin .band (var "x") (u32 255))) (List.Mem.head _) rfl
        (.cons (.E_Var rfl) .nil) (.E_Return (.E_Op (.E_Var rfl) .E_Const rfl))) rfl)))
      .E_Const (by decide)

theorem low_unique : Unique3 lowProg.decls :=
  ⟨fun h1 _ => by simp [Program.decls, Item.decls, lowUD, lowSD, lowGD] at h1,
   fun h1 _ => by simp [Program.decls, Item.decls, lowUD, lowSD, lowGD] at h1⟩

theorem low_coherent : Coherent lowProg.decls := by
  intro f' ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ h1 h2 hne _ _ _
  rcases h1 with ⟨_, hm1, h1⟩ | ⟨_, _, _, _, _, _, hm1, _⟩ <;>
    rcases h2 with ⟨_, hm2, h2⟩ | ⟨_, _, _, _, _, _, hm2, _⟩ <;>
    simp [Program.decls, Item.decls, lowUD, lowSD, lowGD] at hm1 hm2
  rcases hm1 with ⟨_, rfl, rfl, rfl⟩ | ⟨_, rfl, rfl, rfl⟩ | ⟨_, rfl, rfl, rfl⟩ <;>
    rcases hm2 with ⟨_, hf, rfl, rfl⟩ | ⟨_, hf, rfl, rfl⟩ | ⟨_, hf, rfl, rfl⟩ <;>
    first | exact absurd rfl hne | exact absurd hf (by decide) | (subst h1; simp at h2)

theorem low_oneType : OneType lowProg.decls := by
  intro f ts τ₁ τ₂ h1 h2
  rcases h1 with ⟨_, _, hm1, h1⟩ | ⟨_, _, _, _, _, _, hm1, _⟩ <;>
    rcases h2 with ⟨_, _, hm2, h2⟩ | ⟨_, _, _, _, _, _, hm2, _⟩ <;>
    simp [Program.decls, Item.decls, lowUD, lowSD, lowGD] at hm1 hm2
  rcases hm1 with ⟨rfl, rfl, rfl, -⟩ | ⟨rfl, rfl, rfl, -⟩ | ⟨rfl, rfl, rfl, -⟩ <;>
    rcases hm2 with ⟨rfl, hf, rfl, -⟩ | ⟨rfl, hf, rfl, -⟩ | ⟨rfl, hf, rfl, -⟩ <;>
    first | rfl | exact absurd hf (by decide) | (subst h1; simp at h2)

theorem low_viable {f : Name} {ts : List (Ty S4)} {c : Cand S4}
    (h : Viable lowProg.decls f ts c) :
    (c = (lowUD, []) ∧ f = "low" ∧ ts = [tUint]) ∨ (c = (lowSD, []) ∧ f = "low" ∧ ts = [tSize]) ∨
      (c = (lowGD, []) ∧ f = "g") := by
  obtain ⟨d, σs⟩ := c
  obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, hts⟩ | ⟨hd, τ, ps, B, rfl, _⟩⟩ := h
  · simp [Program.decls, Item.decls, lowUD, lowSD, lowGD] at hm
    rcases hm with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩
    · exact .inl ⟨rfl, rfl, hts⟩
    · exact .inr (.inl ⟨rfl, rfl, hts⟩)
    · exact .inr (.inr ⟨rfl, rfl⟩)
  · simp [Program.decls, Item.decls, lowUD, lowSD, lowGD] at hm

theorem low_oneBest : OneBest (funFirst lowProg.decls) :=
  oneBest_of_subsingleton _ fun h1 h2 => by
    rcases low_viable h1 with ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl⟩ <;>
      rcases low_viable h2 with ⟨rfl, hf, h⟩ | ⟨rfl, hf, h⟩ | ⟨rfl, hf⟩ <;>
      first | rfl | exact absurd hf (by decide) | simp at h

theorem low_oneReq :
    ∀ d ∈ lowProg.decls, ∀ h, d.header = some h → OneReq lowProg.decls h.reqs := by
  intro d hd h hh
  simp [Program.decls, Item.decls] at hd
  rcases hd with rfl | rfl | rfl <;> simp [Decl.header, lowUD, lowSD, lowGD] at hh

/-- **The square commutes at every value of `unsigned`**: `low(unsigned)`
converted to `size_t` is `low(size_t)` at the argument widened. -/
theorem low_sq : CoherentSq lowProg.decls := by
  intro f θ₁ ps₁ τ₁ B₁ θ₂ ps₂ τ₂ B₂ h1 h2 hr hne
  rcases h1 with ⟨hm1, rfl⟩ | ⟨_, _, _, _, _, hm1, _⟩ <;>
    rcases h2 with ⟨hm2, rfl⟩ | ⟨_, _, _, _, _, hm2, _⟩ <;>
    simp [Program.decls, Item.decls, lowUD, lowSD, lowGD] at hm1 hm2
  rcases hm1 with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ <;>
    rcases hm2 with ⟨rfl, hf, rfl, rfl⟩ | ⟨rfl, hf, rfl, rfl⟩ | ⟨rfl, hf, rfl, rfl⟩ <;>
    try simp at hf
  · exact absurd rfl hne
  · refine ⟨.inr ⟨.uint, .size, rfl, rfl, rfl, rfl, Four.inj_of_width rfl rfl (by decide)⟩,
      fun {vs v₁ v₂} hv _ e1 e2 => ?_⟩
    cases hv with
    | cons hv hn =>
      cases hn
      obtain ⟨c, rfl, hc⟩ := vty_atom hv
      cases e1 with
      | E_Return he =>
        cases he with
        | E_Op h1 h2 hw =>
          cases h1 with
          | E_Var hl =>
            cases h2
            simp [bindParams] at hl
            subst hl hw
            cases e2 with
            | E_Return he' =>
              cases he' with
              | E_Op h1' h2' hw' =>
                cases h1' with
                | E_Var hl' =>
                  cases h2'
                  simp [bindParams, convs, Ty.subst, Value.conv] at hl'
                  subst hl' hw'
                  obtain ⟨r, hr, he⟩ := Four.band_all (a := .uint) (b := .size) rfl rfl
                    c (.uint 255) hc rfl
                  simp [Four.binTy] at hr
                  subst hr
                  simp only [Value.conv]
                  exact congrArg Value.atom he.symm
  · cases hr with
    | cons h _ =>
      rcases h with h | ⟨a, b, ha, hb, hc⟩
      · simp [Ty.subst] at h
      · simp only [Ty.subst, Ty.atom.injEq] at ha hb
        subst ha hb
        rcases hc with ⟨h, -, -⟩ | hw
        · simp [S4] at h
        · simp [Four.widens_iff, Four.A.widensTo] at hw
  · exact absurd rfl hne
  · exact absurd rfl hne

theorem low_admitted : lowProg.admitted (funFirst lowProg.decls) := by
  refine ⟨low_ok, ?_, ?_, ?_, ?_, ?_, ?_, noSelf_of_check rfl, low_unique,
    low_oneBest, low_oneType, low_oneReq, low_coherent, low_sq⟩
  · simp [Program.decls, Item.decls, Decl.Cond, Body.Cond, Expr.Guarded, Expr.GuardedL, lowUD,
      lowSD, lowGD]
  · simp [Item.tests, Expr.Guarded, Expr.GuardedL]
  · simp [Program.decls, Item.decls, Decl.Fresh, Body.Fresh, lowUD, lowSD, lowGD]
  · simp [ItemsSat, Decl.Sat, Body.Sat, Expr.Sat, Expr.SatL, lowUD, lowSD, lowGD]
  · simp [Program.decls, Item.decls, Decl.Deducible, lowUD, lowSD, lowGD]
  · simp [ItemsReq, Decl.reqCalls, Decl.fname, lowUD, lowSD, lowGD]

/-! ### Admitted: a value passed, initialised and returned at a wider atom

`conversion_variable_widens.cpp` passes a value of `unsigned` to a parameter
of `unsigned long`; here the same with `size_t`, and the other places a
converted value stands:
```
constexpr size_t wide(size_t x) { return x; }
constexpr size_t up(unsigned k) { size_t m = k; return wide(k) + m; }
constexpr size_t fromBool(bool b) { return b; }
static_assert(up(7u) == 14uz);
static_assert(fromBool(true) == 1uz);
```
Each name has one definition.  The resolved program writes each implicit
conversion, of the argument `k` of `wide`, of the initialiser of `m` and of
the returned `b`, as the cast to `size_t` (`Typed.T_Widen`), at atoms that
widen (`widen_convs`). -/

def wideD : Decl S4 := .func none tSize "wide" [val tSize "x"] (.ret (var "x"))
def upD : Decl S4 := .func none tSize "up" [val tUint "k"]
  (.decl tSize "m" (.cast tSize (var "k"))
    (.ret (.bin .add (.call "wide" [tSize] [.cast tSize (var "k")]) (var "m"))))
def fromBoolD : Decl S4 := .func none tSize "fromBool" [val tBool "b"] (.ret (.cast tSize (var "b")))
abbrev widenProg : Program S4 :=
  ⟨[.decl wideD, .decl upD, .decl fromBoolD, .test (eq (.call "up" [tUint] [u32 7]) (uz 14)),
    .test (eq (.call "fromBool" [tBool] [.const (.bool true)]) (uz 1))]⟩

/-- The conversions of `widenProg` do not narrow. -/
theorem widen_convs : S4.Widens .uint .size ∧ S4.Widens .bool .size :=
  ⟨Four.widens_iff.2 rfl, Four.widens_iff.2 rfl⟩

theorem widen_ok : widenProg.ok := by
  items
  · ft
  · refine .D_Fun (fun p hp => by simp at hp; subst hp; exact .atom) .atom ?_
    refine .T_Decl (.T_Widen (.T_Var rfl) widen_convs.1) (.T_Return (.T_Op (b₁ := Four.A.size) (b₂ := Four.A.size) rfl ?_ (.T_Var rfl)))
    exact .T_Call (ps := [val tSize "x"]) (B := .ret (var "x")) (List.Mem.head _) rfl
      (.cons (.T_Widen (.T_Var rfl) widen_convs.1) .nil)
  · refine .D_Fun (fun p hp => by simp at hp; subst hp; exact .atom) .atom ?_
    exact .T_Return (.T_Widen (.T_Var rfl) widen_convs.2)
  · unfold TestOK; ft
  · unfold TestOK; ft

theorem widen_holds : widenProg.holds := by
  items
  · unfold TestHolds
    exact .E_Op (.E_Call (τ := tSize) (ps := [val tUint "k"])
      (B := .decl tSize "m" (.cast tSize (var "k"))
        (.ret (.bin .add (.call "wide" [tSize] [.cast tSize (var "k")]) (var "m"))))
      (List.Mem.tail _ (List.Mem.head _)) rfl (.cons .E_Const .nil)
      (.E_Decl (.E_Cast (.E_Var rfl) rfl) (.E_Return (.E_Op
        (.E_Call (τ := tSize) (ps := [val tSize "x"]) (B := .ret (var "x")) (List.Mem.head _) rfl
          (.cons (.E_Cast (.E_Var rfl) rfl) .nil) (.E_Return (.E_Var rfl)))
        (.E_Var rfl) rfl))))
      .E_Const (by decide)
  · unfold TestHolds
    exact .E_Op (.E_Call (τ := tSize) (ps := [val tBool "b"]) (B := .ret (.cast tSize (var "b")))
      (List.Mem.tail _ (List.Mem.tail _ (List.Mem.head _))) rfl (.cons .E_Const .nil)
      (.E_Return (.E_Cast (.E_Var rfl) rfl))) .E_Const (by decide)

theorem widen_unique : Unique3 widenProg.decls :=
  ⟨fun h1 _ => by simp [Program.decls, Item.decls, wideD, upD, fromBoolD] at h1,
   fun h1 _ => by simp [Program.decls, Item.decls, wideD, upD, fromBoolD] at h1⟩

theorem widen_coherent : Coherent widenProg.decls := by
  intro f' ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ h1 h2 hne _ _ _
  rcases h1 with ⟨_, hm1, h1⟩ | ⟨_, _, _, _, _, _, hm1, _⟩ <;>
    rcases h2 with ⟨_, hm2, h2⟩ | ⟨_, _, _, _, _, _, hm2, _⟩ <;>
    simp [Program.decls, Item.decls, wideD, upD, fromBoolD] at hm1 hm2
  rcases hm1 with ⟨_, rfl, rfl, rfl⟩ | ⟨_, rfl, rfl, rfl⟩ | ⟨_, rfl, rfl, rfl⟩ <;>
    rcases hm2 with ⟨_, h, rfl, rfl⟩ | ⟨_, h, rfl, rfl⟩ | ⟨_, h, rfl, rfl⟩ <;>
    first | exact absurd rfl hne | simp at h

theorem widen_oneType : OneType widenProg.decls := by
  intro f ts τ₁ τ₂ h1 h2
  rcases h1 with ⟨_, _, hm1, _⟩ | ⟨_, _, _, _, _, _, hm1, _⟩ <;>
    rcases h2 with ⟨_, _, hm2, _⟩ | ⟨_, _, _, _, _, _, hm2, _⟩ <;>
    simp [Program.decls, Item.decls, wideD, upD, fromBoolD] at hm1 hm2
  rcases hm1 with ⟨rfl, -⟩ | ⟨rfl, -⟩ | ⟨rfl, -⟩ <;>
    rcases hm2 with ⟨rfl, -⟩ | ⟨rfl, -⟩ | ⟨rfl, -⟩ <;> rfl

theorem widen_oneBest : OneBest (funFirst widenProg.decls) :=
  oneBest_of_subsingleton _ fun {f ts c c'} h1 h2 => by
    obtain ⟨d, σs⟩ := c
    obtain ⟨d', σs'⟩ := c'
    obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, hts⟩ | ⟨hd, τ, ps, B, rfl, _⟩⟩ := h1 <;>
      obtain ⟨hm', ⟨τ', ps', B', rfl, rfl, hts'⟩ | ⟨hd', τ', ps', B', rfl, _⟩⟩ := h2 <;>
      simp [Program.decls, Item.decls, wideD, upD, fromBoolD] at hm hm'
    rcases hm with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ <;>
      rcases hm' with ⟨rfl, h, rfl, rfl⟩ | ⟨rfl, h, rfl, rfl⟩ | ⟨rfl, h, rfl, rfl⟩ <;>
      first | rfl | simp at h

theorem widen_oneReq :
    ∀ d ∈ widenProg.decls, ∀ h, d.header = some h → OneReq widenProg.decls h.reqs := by
  intro d hd h hh
  simp [Program.decls, Item.decls] at hd
  rcases hd with rfl | rfl | rfl <;> simp [Decl.header, wideD, upD, fromBoolD] at hh

theorem widen_admitted : widenProg.admitted (funFirst widenProg.decls) := by
  refine ⟨widen_ok, ?_, ?_, ?_, ?_, ?_, ?_, noSelf_of_check rfl, widen_unique,
    widen_oneBest, widen_oneType, widen_oneReq, widen_coherent,
    coherentSq_of_shape (oneShape_of_check rfl)⟩
  · simp [Program.decls, Item.decls, Decl.Cond, Body.Cond, Expr.Guarded, Expr.GuardedL, wideD,
      upD, fromBoolD]
  · simp [Item.tests, Expr.Guarded, Expr.GuardedL]
  · simp [Program.decls, Item.decls, Decl.Fresh, Body.Fresh, wideD, upD, fromBoolD]
  · simp [ItemsSat, Decl.Sat, Body.Sat, Expr.Sat, Expr.SatL, wideD, upD, fromBoolD]
  · simp [Program.decls, Item.decls, Decl.Deducible, wideD, upD, fromBoolD]
  · simp [ItemsReq, Decl.reqCalls, Decl.fname, wideD, upD, fromBoolD]

/-! ### `conversion_bits.cpp`: not written

`g(int x) { return ~x; }` beside `g(unsigned x) { return ~x; }` needs `~` at
`int`, which `S4` does not type.  The square it asks, `~` at `int` converted to
`unsigned` against `~` at `unsigned` of the converted argument, holds at all
values, and the conversion `int` to `unsigned` is injective
(`Four.compl_int_uint`, `Four.convInj_iff`). -/

/-! ### `bit_not<T>` judged at its use

The library's `bit_not` states no constraint, so it is not judged at its
definition; a call of it is judged at the use (Appendix `app:program`): the
code the standard makes equivalent to the call, `~x`
([bitwise.operations.not]), put in its place, uses a type parameter of the
caller only through what the caller's constraints name (clause 2a).
`bitNotD`, constrained by `HasBitFlip`, is that entity read at its uses.
```
constexpr byte flip_byte(byte x) { return bit_not<byte>{}(x); }
template <typename T> requires HasBitFlip<T>
constexpr T flip(T x) { return bit_not<T>{}(x); }
static_assert(flip_byte(static_cast<byte>(0)) == static_cast<byte>(255));
static_assert(flip(static_cast<byte>(0)) == static_cast<byte>(255));
```
is admitted (`useNamed_admitted`): T-AggUse and T-ObjUse ask `HasBitFlip`
at the argument of `bit_not`, which holds at `byte` by Q-Concept and under
`HasBitFlip<T>` by Q-Named.  The same template constrained by `copyable<T>`
alone, which C++ compiles, is not (`useUnnamed_not_admitted`): `copyable<T>`
entails no `HasBitFlip<T>` (`not_hasBitFlip_copyable`), and names no
requirement that T-Req or T-Conv could use (`names_copyable`). -/

/-- `bit_not<τ>{}(x)` -/
abbrev bitNotCall (τ : Ty S4) : Expr S4 := .ocall (.app "bit_not" [τ]) (.agg (.app "bit_not" [τ]) []) [var "x"]

/-- `static_cast<byte>(n)` -/
abbrev byteOf (n : Nat) : Expr S4 := .cast tByte (i32 n)

def flipByteD : Decl S4 := .func none tByte "flip_byte" [val tByte "x"] (.ret (bitNotCall tByte))

def flipNamedD : Decl S4 :=
  .func (some ⟨["T"], [.concept "HasBitFlip" [tv "T"]]⟩) (tv "T") "flip" [val (tv "T") "x"]
    (.ret (bitNotCall (tv "T")))

def flipUnnamedD : Decl S4 :=
  .func (some ⟨["T"], [.concept "copyable" [tv "T"]]⟩) (tv "T") "flip" [val (tv "T") "x"]
    (.ret (bitNotCall (tv "T")))

abbrev useNamedProg : Program S4 :=
  ⟨[.decl copyConstructibleD, .decl hasBitFlipD, .decl bitNotD, .decl flipByteD, .decl flipNamedD,
    .test (eq (.call "flip_byte" [tByte] [byteOf 0]) (byteOf 255)),
    .test (eq (.call "flip" [tByte] [byteOf 0]) (byteOf 255))]⟩

abbrev useUnnamedProg : Program S4 :=
  ⟨[.decl copyConstructibleD, .decl copyableD, .decl hasBitFlipD, .decl bitNotD, .decl flipUnnamedD,
    .test (eq (.call "flip" [tByte] [byteOf 0]) (byteOf 255))]⟩

/-- `bit_not<τ>{}(x)` at `τ`, where `HasBitFlip<τ>` is entailed: T-ObjUse
over T-AggUse, each asking the constraint of `bit_not` at `τ`. -/
theorem bitNotCall_typed {P : List (Decl S4)} {Δ : List (Constr S4)} {Γ : Ctx S4} {τ : Ty S4}
    (hP : bitNotD ∈ P) (hQ : Ent P Δ (.concept "HasBitFlip" [τ])) (hτ : ∃ βs, TyOK P βs τ)
    (hx : Γ.lookup "x" = some τ) : Typed P Δ Γ (bitNotCall τ) τ := by
  have hE : EntAll P Δ ([Constr.concept "HasBitFlip" [tv "T"]].map
      (Constr.subst (TSubst.mk ["T"] [τ]))) := by
    simpa [Constr.subst, Ty.substL, Ty.subst, TSubst.mk, List.lookup] using EntAll.cons hQ EntAll.nil
  refine Typed.T_ObjUse (αs := ["T"]) (Qs := [.concept "HasBitFlip" [tv "T"]]) (fs := [])
    (τ := tv "T") (ps := [cref (tv "T") "x"]) (B := .ret (.un .compl (var "x")))
    (Typed.T_AggUse (c := some ⟨tv "T", [cref (tv "T") "x"], .ret (.un .compl (var "x"))⟩)
      hP rfl (by simpa using hτ) hE TArgs.nil) hP rfl hE ?_ ?_
  · refine TArgs.cons (Typed.T_Var ?_) TArgs.nil
    simpa [Ty.subst, TSubst.mk, List.lookup] using hx
  · simp [Ty.subst, TSubst.mk]

theorem useNamed_ok : useNamedProg.ok := by
  have hB : Typed [copyConstructibleD, hasBitFlipD] [.concept "HasBitFlip" [tv "T"]]
      (ctx [cref (tv "T") "x"] ++ fieldCtx []) (.un .compl (var "x")) (tv "T") :=
    Typed.T_Req (ps := [val (tv "T") "a"]) (rs := [⟨.un .compl (var "a"), .sameAs, tv "T"⟩])
      (es := [var "x"])
      (Names.unfold (Names.here (by mem)) (by mem) (List.Mem.tail _ (List.Mem.head _)) rfl) (by mem)
      (by ft) rfl
  have h1 : Typed [copyConstructibleD, hasBitFlipD, bitNotD] [] (ctx [val tByte "x"]) (bitNotCall tByte) tByte :=
    bitNotCall_typed (by mem) (by ft) ⟨[], .atom⟩ rfl
  have h2 : Typed [copyConstructibleD, hasBitFlipD, bitNotD, flipByteD] [.concept "HasBitFlip" [tv "T"]]
      (ctx [val (tv "T") "x"]) (bitNotCall (tv "T")) (tv "T") :=
    bitNotCall_typed (by mem) (.Q_Named (.here (by mem))) ⟨["T"], .var (by mem)⟩ rfl
  items
  · ft
  · ft
  · ft
  · ft
  · ft
  · unfold TestOK; ft
  · unfold TestOK
    have h : Typed [copyConstructibleD, hasBitFlipD, bitNotD, flipByteD, flipNamedD] [] [] (.call "flip" [tByte] [byteOf 0]) tByte := by
      apply Typed.T_Use (σs := [tByte]) <;> ft
    ft

theorem useNamed_unique : Unique3 useNamedProg.decls := by
  constructor
  · intro h h' O fs fs' c c' h1 h2
    simp [Program.decls, Item.decls, copyConstructibleD, hasBitFlipD, bitNotD, flipByteD, flipNamedD] at h1 h2
    obtain ⟨rfl, rfl, rfl, rfl⟩ := h1
    obtain ⟨rfl, -, rfl, rfl⟩ := h2
    exact ⟨rfl, rfl, rfl⟩
  · intro αs αs' C Qs Qs' h1 h2
    simp [Program.decls, Item.decls, copyConstructibleD, hasBitFlipD, bitNotD, flipByteD, flipNamedD] at h1 h2
    rcases h1 with ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ <;>
      rcases h2 with ⟨rfl, h2, rfl⟩ | ⟨rfl, h2, rfl⟩ <;>
      first | exact ⟨rfl, rfl⟩ | simp_all

theorem useNamed_viable {f : Name} {ts : List (Ty S4)} {c : Cand S4}
    (h : Viable useNamedProg.decls f ts c) :
    (c = (flipByteD, []) ∧ f = "flip_byte") ∨ (∃ σ, c = (flipNamedD, [σ]) ∧ f = "flip" ∧ ts = [σ]) := by
  obtain ⟨d, σs⟩ := c
  obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, _⟩ | ⟨hd, τ, ps, B, rfl, hl, -, hts⟩⟩ := h
  · simp [Program.decls, Item.decls, copyConstructibleD, hasBitFlipD, bitNotD, flipByteD, flipNamedD] at hm
    obtain ⟨rfl, rfl, rfl, rfl⟩ := hm
    exact .inl ⟨rfl, rfl⟩
  · simp [Program.decls, Item.decls, copyConstructibleD, hasBitFlipD, bitNotD, flipByteD, flipNamedD] at hm
    obtain ⟨rfl, rfl, rfl, rfl, rfl⟩ := hm
    match σs, hl with
    | [σ], _ =>
      refine .inr ⟨σ, rfl, rfl, ?_⟩
      subst hts; simp [Ty.subst, TSubst.mk, List.lookup, Param.subst]

theorem useNamed_oneBest : OneBest (funFirst useNamedProg.decls) :=
  oneBest_of_subsingleton _ fun h1 h2 => by
    rcases useNamed_viable h1 with ⟨rfl, rfl⟩ | ⟨σ, rfl, rfl, rfl⟩ <;>
      rcases useNamed_viable h2 with ⟨rfl, he⟩ | ⟨σ', rfl, he, hts⟩
    · rfl
    · exact absurd he (by decide)
    · exact absurd he (by decide)
    · simp at hts; subst hts; rfl

theorem useNamed_oneType : OneType useNamedProg.decls := by
  intro f ts τ₁ τ₂ h1 h2
  have key : ∀ {τ}, Returns useNamedProg.decls f ts τ →
      (f = "flip_byte" ∧ τ = tByte) ∨ (f = "flip" ∧ ts = [τ]) := by
    intro τ h
    rcases h with ⟨ps, B, hm, hts⟩ | ⟨αs, Qs, τ₀, ps, B, σs, hm, hl, hts, hτ⟩
    · simp [Program.decls, Item.decls, copyConstructibleD, hasBitFlipD, bitNotD, flipByteD, flipNamedD] at hm
      obtain ⟨rfl, rfl, rfl, rfl⟩ := hm
      exact .inl ⟨rfl, rfl⟩
    · simp [Program.decls, Item.decls, copyConstructibleD, hasBitFlipD, bitNotD, flipByteD, flipNamedD] at hm
      obtain ⟨⟨rfl, rfl⟩, rfl, rfl, rfl, rfl⟩ := hm
      match σs, hl with
      | [σ], _ =>
        refine .inr ⟨rfl, ?_⟩
        subst hts hτ; simp [Ty.subst, TSubst.mk, List.lookup]
  rcases key h1 with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ <;> rcases key h2 with ⟨he, rfl⟩ | ⟨he, hts⟩
  · rfl
  · exact absurd he (by decide)
  · exact absurd he (by decide)
  · simpa using hts

theorem names_useNamed {Q : Constr S4}
    (h : Names useNamedProg.decls [.concept "HasBitFlip" [tv "T"]] Q) :
    Q ∈ [.concept "HasBitFlip" [tv "T"], .concept "copy_constructible" [tv "T"], bitFlipReq] := by
  refine names_closed (fun Q hQ => by simp at hQ; simp [hQ]) ?_ h
  intro C σs αs Qs Q hL hc hq
  simp [Program.decls, Item.decls, copyConstructibleD, hasBitFlipD, bitNotD, flipByteD, flipNamedD] at hc hL
  rcases hc with ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ <;>
    simp at hL <;> subst hL <;> simp at hq ⊢
  rcases hq with rfl | rfl <;>
    simp [Constr.subst, Ty.substL, Ty.subst, TSubst.mk, List.lookup, Param.subst, Req.subst,
      Expr.subst]

/-- `OneReq` under `HasBitFlip<T>`, the header of `bit_not` and of `flip`, as
`oneReq_flip2`. -/
theorem oneReq_useNamed : OneReq useNamedProg.decls [.concept "HasBitFlip" [tv "T"]] := by
  have key : ∀ {ps : List (Param S4)} {rs : List (Req S4)},
      Names useNamedProg.decls [.concept "HasBitFlip" [tv "T"]] (.requires ps rs) →
      ps = [val (tv "T") "a"] ∧ rs = [⟨.un .compl (var "a"), .sameAs, tv "T"⟩] := fun hn => by
    have := names_useNamed hn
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

theorem useNamed_oneReq :
    ∀ d ∈ useNamedProg.decls, ∀ h, d.header = some h → OneReq useNamedProg.decls h.reqs :=
  fun d hd h hh => by
    simp [Program.decls, Item.decls] at hd
    rcases hd with rfl | rfl | rfl | rfl | rfl <;>
      simp [Decl.header, copyConstructibleD, hasBitFlipD, bitNotD, flipByteD, flipNamedD] at hh
    all_goals (subst hh; exact oneReq_useNamed)

/-- A call reaches `flip_byte`, or the instance of `flip` at the one type of
its argument. -/
theorem useNamed_coherent : Coherent useNamedProg.decls := by
  intro f ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ h1 h2 hne _ _ _
  have key : ∀ {ps : List (Param S4)} {B : Body S4}, Picks useNamedProg.decls f ts ps B →
      (f = "flip_byte" ∧ ps = [val tByte "x"] ∧ B = .ret (bitNotCall tByte)) ∨
      ∃ T, f = "flip" ∧ ts = [T] ∧ ps = [val (tv "T") "x"].map (Param.subst (TSubst.mk ["T"] [T])) ∧
        B = (Body.ret (bitNotCall (tv "T")) : Body S4).subst (TSubst.mk ["T"] [T]) := by
    intro ps B h
    rcases h with ⟨τ, hm, _⟩ | ⟨h, τ₀, ps₀, B₀, σs, τ, hm, hi, hts⟩
    · simp [Program.decls, Item.decls, copyConstructibleD, hasBitFlipD, bitNotD, flipByteD, flipNamedD] at hm
      obtain ⟨rfl, rfl, rfl, rfl⟩ := hm
      exact .inl ⟨rfl, rfl, rfl⟩
    · simp [Program.decls, Item.decls, copyConstructibleD, hasBitFlipD, bitNotD, flipByteD, flipNamedD] at hm
      obtain ⟨rfl, rfl, rfl, rfl, rfl⟩ := hm
      simp only [Decl.inst] at hi
      split at hi
      · rename_i hl
        match σs, hl with
        | [T], _ =>
          simp only [Decl.subst, Option.some.injEq, Decl.func.injEq, true_and] at hi
          obtain ⟨rfl, rfl, rfl⟩ := hi
          refine .inr ⟨T, rfl, ?_, rfl, rfl⟩
          subst hts
          simp [Param.subst, Ty.subst, TSubst.mk, List.lookup]
      · exact nomatch hi
  rcases key h1 with ⟨rfl, rfl, rfl⟩ | ⟨T, rfl, rfl, rfl, rfl⟩ <;>
    rcases key h2 with ⟨he, rfl, rfl⟩ | ⟨T', he, hts, rfl, rfl⟩
  · exact absurd rfl hne
  · exact absurd he (by decide)
  · exact absurd he (by decide)
  · simp only [List.cons.injEq, and_true] at hts
    subst hts
    exact absurd rfl hne

/-- **Admitted**: `bit_not<byte>{}(x)` in a function, and `bit_not<T>{}(x)`
in a template whose constraint names `~` on `T`. -/
theorem useNamed_admitted : useNamedProg.admitted (funFirst useNamedProg.decls) := by
  refine ⟨useNamed_ok, ?_, ?_, ?_, ?_, ?_, ?_, noSelf_of_check rfl, useNamed_unique,
    useNamed_oneBest, useNamed_oneType, useNamed_oneReq, useNamed_coherent,
    coherentSq_of_shape (oneShape_of_check rfl)⟩
  · simp [Program.decls, Item.decls, Decl.Cond, Body.Cond, Expr.Guarded, Expr.GuardedL, copyConstructibleD, hasBitFlipD, bitNotD, flipByteD, flipNamedD]
  · simp [Item.tests, Expr.Guarded, Expr.GuardedL]
  · simp [Program.decls, Item.decls, Decl.Fresh, Body.Fresh, copyConstructibleD, hasBitFlipD, bitNotD, flipByteD, flipNamedD]
  · simp [ItemsSat, Decl.Sat, Body.Sat, Expr.Sat, Expr.SatL, copyConstructibleD, hasBitFlipD, bitNotD, flipByteD, flipNamedD]
  · simp [Program.decls, Item.decls, Decl.Deducible, Ty.Occurs, copyConstructibleD, hasBitFlipD, bitNotD, flipByteD, flipNamedD]
  · simp [ItemsReq, Decl.reqCalls, Constr.reqCalls, Decl.fname, copyConstructibleD, hasBitFlipD, bitNotD, flipByteD, flipNamedD]

/-- Under `copyable<T>` only `copyable<T>` is named: the library concept has
no constraint to unfold. -/
theorem names_copyable {Q : Constr S4}
    (h : Names [copyConstructibleD, copyableD, hasBitFlipD, bitNotD] [.concept "copyable" [tv "T"]] Q) :
    Q = .concept "copyable" [tv "T"] := by
  have := names_closed (L := [.concept "copyable" [tv "T"]]) (fun Q hQ => hQ) ?_ h
  · simpa using this
  intro C σs αs Qs Q hL hc hq
  simp at hL
  obtain ⟨rfl, rfl⟩ := hL
  simp [copyConstructibleD, copyableD, hasBitFlipD, bitNotD] at hc
  obtain ⟨rfl, rfl⟩ := hc
  simp at hq

/-- `copyable<T>` does not entail `HasBitFlip<T>`: `~a` at `T a` has no rule,
and nothing named requires it. -/
theorem not_hasBitFlip_copyable :
    ¬ Ent [copyConstructibleD, copyableD, hasBitFlipD, bitNotD] [.concept "copyable" [tv "T"]]
      (.concept "HasBitFlip" [tv "T"]) := by
  intro h
  cases h with
  | Q_Named hN => simpa using names_copyable hN
  | Q_Concept hd _ hQ =>
    simp only [List.mem_cons, List.mem_nil_iff, or_false] at hd
    rcases hd with hd | hd | hd | hd
    · simp [copyConstructibleD] at hd
    · simp [copyableD] at hd
    · cases hd
      cases hQ with
      | cons _ hQ =>
        cases hQ with
        | cons hR _ =>
          cases hR with
          | Q_Named hN => cases names_copyable hN
          | Q_Req hrs =>
            cases hrs with
            | cons he _ =>
              cases he with
              | T_Req hN _ _ _ => cases names_copyable hN
              | T_Conv hN _ _ _ => cases names_copyable hN
    · simp [bitNotD] at hd

/-- `flip` under `copyable<T>` is not ok: `bit_not<T>{}` and its call ask
`HasBitFlip<T>` (T-AggUse, T-ObjUse), which `copyable<T>` does not entail,
and no constraint names the call itself (T-Req, T-Conv). -/
theorem flipUnnamed_not_ok :
    ¬ DeclOK [copyConstructibleD, copyableD, hasBitFlipD, bitNotD] flipUnnamedD := by
  intro h
  cases h with
  | D_Template _ _ _ _ hB =>
    cases hB with
    | T_Return he =>
      cases he with
      | T_Req hN _ _ _ => cases names_copyable hN
      | T_Conv hN _ _ _ => cases names_copyable hN
      | T_ObjUse _ hm _ hQ _ _ =>
        simp [copyConstructibleD, copyableD, hasBitFlipD, bitNotD] at hm
        obtain ⟨⟨rfl, rfl⟩, rfl, rfl, rfl, rfl⟩ := hm
        cases hQ with
        | cons hQ _ =>
          exact not_hasBitFlip_copyable
            (by simpa [Constr.subst, Ty.substL, Ty.subst, TSubst.mk, List.lookup] using hQ)

/-- **Not admitted**, at every ranking, although C++ compiles it: the
constraint of the caller does not name `~` on `T`. -/
theorem useUnnamed_not_admitted (R : Ranking useUnnamedProg.decls) : ¬ useUnnamedProg.admitted R := by
  intro h
  have hok := h.ok
  simp only [Program.ok, ItemsOK, List.nil_append, List.cons_append] at hok
  exact flipUnnamed_not_ok hok.2.2.2.2.1

end Listings

end Jlt.Featherweight
