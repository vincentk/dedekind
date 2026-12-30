import Jlt.Agreement

/-!
# The image is well typed in System F

The target of `Jlt.Agreement` given the types of System F with constants and
a typing judgement (`HasTy`), and the theorem that every image is well typed
at the image of its type: expressions, entailments, bodies, declarations, the
let chain of a program, and values.

The judgement is that of System F in the style of Curry (Pierce, TAPL,
Section 23.6 (to verify)): the λ of a term carries no type and the
derivation chooses it; `Λ` and the application to types are kept in the
term as markers, the derivation choosing the bound variables and the types
put in.  A Church-style term (Girard, Lafont and Taylor, Chapter 11 (to
verify)) is the derivation with these choices written in.  Added to the
textbook calculus: a base type for each atom and the constants of the atoms
at it; tuples and projections (products, which Figure `fig:fiter` encodes);
`if` at the base type `bool`; the operators and the cast as typed
constants; `iter` at `size_t → A → (size_t → A → A) → A`; λ and the arrow
over several variables at once.

The image of a type is a function, read off an environment that the
declarations build in order (`ienv`): a struct is the product of the images
of its fields, a struct template applied is that product with the images of
its arguments put in; a constraint is the type of its record.
-/

set_option autoImplicit false

namespace Jlt.Featherweight

variable {S : Atoms}

/-! ## Types of the target -/

inductive FTy (S : Atoms) where
  | var : Name → FTy S
  /-- The base type of an atom. -/
  | base : S.A → FTy S
  /-- `T₁ → … → Tₙ → T`, over several arguments at once. -/
  | arr : List (FTy S) → FTy S → FTy S
  /-- `∀ ᾱ. T` -/
  | all : List Name → FTy S → FTy S
  /-- `T₁ × … × Tₙ` -/
  | prod : List (FTy S) → FTy S

mutual
/-- `T[Ū/ᾱ]`.  Under `∀ β̄` the bound names are taken out of the
substitution; capture is not avoided, and is not met below, where no type
put in has a free variable bound under a `∀` it passes. -/
def FTy.substF (θ : List (Name × FTy S)) : FTy S → FTy S
  | .var α => (θ.lookup α).getD (.var α)
  | .base b => .base b
  | .arr Ts T => .arr (FTy.substFL θ Ts) (T.substF θ)
  | .all βs T => .all βs (T.substF (θ.filter (fun p => !(βs.contains p.1))))
  | .prod Ts => .prod (FTy.substFL θ Ts)
def FTy.substFL (θ : List (Name × FTy S)) : List (FTy S) → List (FTy S)
  | [] => []
  | T :: Ts => T.substF θ :: FTy.substFL θ Ts
end

theorem FTy.substFL_eq (θ : List (Name × FTy S)) : ∀ l : List (FTy S), FTy.substFL θ l = l.map (FTy.substF θ)
  | [] => rfl
  | T :: l => by simp only [FTy.substFL, List.map]; rw [FTy.substFL_eq θ l]

/-- A type without `∀` whose variables are among `αs`. -/
inductive FVIn (αs : List Name) : FTy S → Prop
  | var {α : Name} : α ∈ αs → FVIn αs (.var α)
  | base {b : S.A} : FVIn αs (.base b)
  | arr {Ts : List (FTy S)} {T : FTy S} : (∀ U ∈ Ts, FVIn αs U) → FVIn αs T → FVIn αs (.arr Ts T)
  | prod {Ts : List (FTy S)} : (∀ U ∈ Ts, FVIn αs U) → FVIn αs (.prod Ts)

/-- `α` is free in `T`. -/
inductive FTy.Free (α : Name) : FTy S → Prop
  | var : FTy.Free α (.var α)
  | arrL {Ts : List (FTy S)} {T U : FTy S} : T ∈ Ts → FTy.Free α T → FTy.Free α (.arr Ts U)
  | arrR {Ts : List (FTy S)} {U : FTy S} : FTy.Free α U → FTy.Free α (.arr Ts U)
  | all {βs : List Name} {T : FTy S} : α ∉ βs → FTy.Free α T → FTy.Free α (.all βs T)
  | prod {Ts : List (FTy S)} {T : FTy S} : T ∈ Ts → FTy.Free α T → FTy.Free α (.prod Ts)

abbrev TCtx (S : Atoms) := List (TVar × FTy S)

/-! ## The typing judgement -/

mutual
/-- `Ω ⊢ t : T`. -/
inductive HasTy : TCtx S → Tm S → FTy S → Prop
  | var {Ω : TCtx S} {a : TVar} {T : FTy S} : Ω.lookup a = some T → HasTy Ω (.var a) T
  | const {Ω : TCtx S} {c : S.V} : HasTy Ω (.const c) (.base (S.atomOf c))
  | lam {Ω : TCtx S} {xs : List TVar} {b : Tm S} {Ts : List (FTy S)} {T : FTy S} :
      xs.length = Ts.length → HasTy (xs.zip Ts ++ Ω) b T → HasTy Ω (.lam xs b) (.arr Ts T)
  | app {Ω : TCtx S} {f : Tm S} {as : List (Tm S)} {Ts : List (FTy S)} {T : FTy S} :
      HasTy Ω f (.arr Ts T) → HasTyL Ω as Ts → HasTy Ω (.app f as) T
  /-- `Λ ᾱ. t`, `ᾱ` not free in the context. -/
  | tlam {Ω : TCtx S} {b : Tm S} {αs : List Name} {T : FTy S} :
      (∀ α ∈ αs, ∀ a U, (a, U) ∈ Ω → ¬ U.Free α) → HasTy Ω b T → HasTy Ω (.tlam b) (.all αs T)
  /-- `t [Ū]`. -/
  | tapp {Ω : TCtx S} {t : Tm S} {αs : List Name} {T : FTy S} {Us : List (FTy S)} :
      HasTy Ω t (.all αs T) → Us.length = αs.length → HasTy Ω (.tapp t) (T.substF (αs.zip Us))
  | tuple {Ω : TCtx S} {ts : List (Tm S)} {Ts : List (FTy S)} :
      HasTyL Ω ts Ts → HasTy Ω (.tuple ts) (.prod Ts)
  | proj {Ω : TCtx S} {t : Tm S} {Ts : List (FTy S)} {k : Nat} {T : FTy S} :
      HasTy Ω t (.prod Ts) → Ts[k]? = some T → HasTy Ω (.proj k t) T
  | ite {Ω : TCtx S} {c a b : Tm S} {T : FTy S} :
      HasTy Ω c (.base S.bool) → HasTy Ω a T → HasTy Ω b T → HasTy Ω (.ite c a b) T
  | un {Ω : TCtx S} {u : S.USym} {t : Tm S} {a b : S.A} :
      S.unTy u a = some b → HasTy Ω t (.base a) → HasTy Ω (.un u t) (.base b)
  | bin {Ω : TCtx S} {o : S.BSym} {t₁ t₂ : Tm S} {a₁ a₂ b : S.A} :
      S.binTy o a₁ a₂ = some b → HasTy Ω t₁ (.base a₁) → HasTy Ω t₂ (.base a₂) →
      HasTy Ω (.bin o t₁ t₂) (.base b)
  | pbin {Ω : TCtx S} {o : S.PSym} {t₁ t₂ : Tm S} {a₁ a₂ b : S.A} :
      S.pbinTy o a₁ a₂ = some b → HasTy Ω t₁ (.base a₁) → HasTy Ω t₂ (.base a₂) →
      HasTy Ω (.pbin o t₁ t₂) (.base b)
  | cast {Ω : TCtx S} {b a : S.A} {t : Tm S} :
      S.castable a b = true → HasTy Ω t (.base a) → HasTy Ω (.cast b t) (.base b)
  /-- `iter : size_t → A → (size_t → A → A) → A`. -/
  | iter {Ω : TCtx S} {tn ta tf : Tm S} {T : FTy S} :
      HasTy Ω tn (.base S.size) → HasTy Ω ta T → HasTy Ω tf (.arr [.base S.size, T] T) →
      HasTy Ω (.iter tn ta tf) T
inductive HasTyL : TCtx S → List (Tm S) → List (FTy S) → Prop
  | nil {Ω : TCtx S} : HasTyL Ω [] []
  | cons {Ω : TCtx S} {t : Tm S} {ts : List (Tm S)} {T : FTy S} {Ts : List (FTy S)} :
      HasTy Ω t T → HasTyL Ω ts Ts → HasTyL Ω (t :: ts) (T :: Ts)
end

theorem HasTyL.append {Ω : TCtx S} : ∀ {ts us : List (Tm S)} {Ts Us : List (FTy S)},
    HasTyL Ω ts Ts → HasTyL Ω us Us → HasTyL Ω (ts ++ us) (Ts ++ Us)
  | _, _, _, _, .nil, h => h
  | _, _, _, _, .cons a b, h => .cons a (HasTyL.append b h)

theorem HasTyL.map {Ω : TCtx S} {α : Type} (f : α → Tm S) (g : α → FTy S) :
    ∀ (l : List α), (∀ x ∈ l, HasTy Ω (f x) (g x)) → HasTyL Ω (l.map f) (l.map g)
  | [], _ => .nil
  | x :: l, h => .cons (h x (List.mem_cons_self ..)) (HasTyL.map f g l (fun y hy => h y (List.mem_cons_of_mem _ hy)))

theorem hasTyL_projs {Ω : TCtx S} {t : Tm S} {Ts : List (FTy S)} (h : HasTy Ω t (.prod Ts)) :
    HasTyL Ω (projs Ts.length t) Ts := by
  have key : ∀ (n : Nat) (Us : List (FTy S)), n + Us.length = Ts.length →
      (∀ k (U : FTy S), Us[k]? = some U → Ts[n + k]? = some U) →
      HasTyL Ω ((List.range' n Us.length).map fun k => .proj k t) Us := by
    intro n Us
    induction Us generalizing n with
    | nil => intro _ _; exact .nil
    | cons U Us ih =>
      intro hl hk
      simp only [List.length_cons, List.range'_succ, List.map_cons]
      refine .cons (.proj h (by simpa using hk 0 U rfl)) (ih (n + 1) (by simp at hl ⊢; omega) ?_)
      intro k U' hU'
      have := hk (k + 1) U' (by simpa using hU')
      rwa [show n + (k + 1) = n + 1 + k by omega] at this
  have := key 0 Ts (by simp) (fun k U h => by simpa using h)
  simpa [projs, List.range_eq_range'] using this

/-! ## The image of types -/

/-- The entries of the image: for a struct, its type parameters and the
images of its fields; for a concept, its type parameters and the record types
of its constraints, each over the parameters. -/
structure IEnv (S : Atoms) where
  s : List (Name × List Name × List (FTy S))
  c : List (Name × List Name × List (FTy S))

mutual
/-- `⟦τ⟧`.  A name without an entry, or applied to the wrong number of types,
has the empty product (no such type is formed in an admitted program). -/
def tyImg (E : IEnv S) : Ty S → FTy S
  | .var α => .var α
  | .atom b => .base b
  | .str O => match E.s.lookup O with
    | some ([], Ts) => .prod Ts
    | _ => .prod []
  | .app O σs => match E.s.lookup O with
    | some (βs, Ts) =>
      if βs.length = σs.length then .prod (Ts.map (FTy.substF (βs.zip (tyImgL E σs)))) else .prod []
    | none => .prod []
def tyImgL (E : IEnv S) : List (Ty S) → List (FTy S)
  | [] => []
  | σ :: σs => tyImg E σ :: tyImgL E σs
end

theorem tyImgL_eq (E : IEnv S) : ∀ l : List (Ty S), tyImgL E l = l.map (tyImg E)
  | [] => rfl
  | σ :: l => by simp only [tyImgL, List.map]; rw [tyImgL_eq E l]

/-- The type of the record of a constraint: a concept, the product of the
record types of its constraints at its arguments; a `requires`, the product
of the types of the functions it requires. -/
def cImg (E : IEnv S) : Constr S → FTy S
  | .concept C σs => match E.c.lookup C with
    | some (βs, Rs) =>
      if βs.length = σs.length then .prod (Rs.map (FTy.substF (βs.zip (σs.map (tyImg E))))) else .prod []
    | none => .prod []
  | .requires ps rs => .prod (rs.map fun r => .arr (ps.map fun p => tyImg E p.ty) (tyImg E r.ty))

def hps : Option (Header S) → List Name
  | none => []
  | some h => h.params

/-- The type of a declaration's image. -/
def dImg (E : IEnv S) : Decl S → FTy S
  | .func none τ _ ps _ => .arr (ps.map fun p => tyImg E p.ty) (tyImg E τ)
  | .func (some h) τ _ ps _ =>
    .all h.params (.arr (h.reqs.map (cImg E)) (.arr (ps.map fun p => tyImg E p.ty) (tyImg E τ)))
  | .struct none _ fs (some c) =>
    .arr (c.params.map (fun p => tyImg E p.ty) ++ fs.map fun f => tyImg E f.1) (tyImg E c.ret)
  | .struct (some h) _ fs (some c) =>
    .all h.params (.arr (h.reqs.map (cImg E))
      (.arr (c.params.map (fun p => tyImg E p.ty) ++ fs.map fun f => tyImg E f.1) (tyImg E c.ret)))
  | _ => .prod []

/-- The entry of a declaration, its parts imaged in the declarations before it. -/
def IEnv.add (E : IEnv S) : Decl S → IEnv S
  | .struct h O fs _ => ⟨E.s ++ [(O, hps h, fs.map fun f => tyImg E f.1)], E.c⟩
  | .concept αs C Qs => ⟨E.s, E.c ++ [(C, αs, Qs.map (cImg E))]⟩
  | _ => E

/-- The environment of the image of types, built in program order. -/
def ienv (P : List (Decl S)) : IEnv S := P.foldl IEnv.add ⟨[], []⟩

theorem ienv_snoc (P : List (Decl S)) (d : Decl S) : ienv (P ++ [d]) = (ienv P).add d := by
  simp [ienv, List.foldl_append]

/-! ## Variables of a type of FJlt -/

inductive VIn (αs : List Name) : Ty S → Prop
  | var {α : Name} : α ∈ αs → VIn αs (.var α)
  | atom {b : S.A} : VIn αs (.atom b)
  | str {O : Name} : VIn αs (.str O)
  | app {O : Name} {σs : List (Ty S)} : (∀ σ ∈ σs, VIn αs σ) → VIn αs (.app O σs)

theorem TyOK.vin {P : List (Decl S)} {αs : List Name} {τ : Ty S} (h : TyOK P αs τ) : VIn αs τ := by
  induction h with
  | var h => exact .var h
  | atom => exact .atom
  | str _ => exact .str
  | app _ _ _ ih => exact .app ih

/-- The variables of a constraint among `αs`. -/
def CVIn (αs : List Name) : Constr S → Prop
  | .concept _ σs => ∀ σ ∈ σs, VIn αs σ
  | .requires ps rs => (∀ p ∈ ps, VIn αs p.ty) ∧ ∀ r ∈ rs, VIn αs r.ty

theorem QOK.cvin {P : List (Decl S)} {αs : List Name} {Q : Constr S} (h : QOK P αs Q) : CVIn αs Q := by
  cases h with
  | concept _ _ hσ => exact fun σ h => (hσ σ h).vin
  | requires _ hp hr => exact ⟨fun p h => (hp p h).vin, fun r h => (hr r h).1.vin⟩

theorem lookup_mem {β : Type} : ∀ {l : List (Name × β)} {a : Name} {b : β}, l.lookup a = some b → (a, b) ∈ l
  | [], _, _, h => nomatch h
  | (k, v) :: l, a, b, h => by
    rw [lookup_cons] at h
    by_cases e : a = k
    · simp [e] at h; subst e; subst h; exact List.mem_cons_self ..
    · simp [e] at h; exact List.mem_cons_of_mem _ (lookup_mem h)

theorem lookup_zip_map {β γ : Type} (g : β → γ) (α : Name) (αs : List Name) (σs : List β) :
    (αs.zip (σs.map g)).lookup α = ((αs.zip σs).lookup α).map g := by
  rw [zip_map_right', lookup_map_snd]

theorem VIn.subst {αs βs : List Name} {σs : List (Ty S)} (hσ : ∀ σ ∈ σs, VIn αs σ)
    (hl : σs.length = βs.length) {τ : Ty S} (h : VIn βs τ) : VIn αs (τ.subst (TSubst.mk βs σs)) := by
  induction h with
  | var hα =>
    obtain ⟨σ, hσ'⟩ := lookup_zip_some (β := Ty S) hα hl
    simp only [Ty.subst, TSubst.mk, hσ', Option.getD_some]
    exact hσ σ ((List.of_mem_zip (lookup_mem hσ')).2)
  | atom => exact .atom
  | str => exact .str
  | app _ ih =>
    simp only [Ty.subst, Ty.substL_eq]
    exact .app (fun σ hm => by
      obtain ⟨σ', hm', rfl⟩ := List.mem_map.1 hm
      exact ih σ' hm')

/-! ## Substitution in the target's types -/

theorem FVIn.mono {αs βs : List Name} (hs : ∀ α ∈ αs, α ∈ βs) {T : FTy S} (h : FVIn αs T) :
    FVIn βs T := by
  induction h with
  | var h => exact .var (hs _ h)
  | base => exact .base
  | arr _ _ ih ih' => exact .arr ih ih'
  | prod _ ih => exact .prod ih

theorem FVIn.subst_nil {θ : List (Name × FTy S)} {T : FTy S} (h : FVIn [] T) : T.substF θ = T := by
  induction h with
  | var h => exact nomatch h
  | base => rfl
  | arr _ _ ih ih' =>
    simp only [FTy.substF, FTy.substFL_eq, ih']
    rw [List.map_congr_left ih, List.map_id']
  | prod _ ih =>
    simp only [FTy.substF, FTy.substFL_eq]
    rw [List.map_congr_left ih, List.map_id']

theorem FVIn.substF {αs βs : List Name} {Us : List (FTy S)} (hU : ∀ U ∈ Us, FVIn αs U)
    (hl : Us.length = βs.length) {T : FTy S} (h : FVIn βs T) : FVIn αs (T.substF (βs.zip Us)) := by
  induction h with
  | var hα =>
    obtain ⟨U, hU'⟩ := lookup_zip_some (β := FTy S) hα hl
    simp only [FTy.substF, hU', Option.getD_some]
    exact hU U ((List.of_mem_zip (lookup_mem hU')).2)
  | base => exact .base
  | arr _ _ ih ih' =>
    simp only [FTy.substF, FTy.substFL_eq]
    exact .arr (fun U hm => by obtain ⟨U', hm', rfl⟩ := List.mem_map.1 hm; exact ih U' hm') ih'
  | prod _ ih =>
    simp only [FTy.substF, FTy.substFL_eq]
    exact .prod (fun U hm => by obtain ⟨U', hm', rfl⟩ := List.mem_map.1 hm; exact ih U' hm')

/-- Composition of substitutions. -/
theorem FVIn.subst_comp {βs : List Name} {Us : List (FTy S)} (θ : List (Name × FTy S))
    (hl : Us.length = βs.length) {T : FTy S} (h : FVIn βs T) :
    (T.substF (βs.zip Us)).substF θ = T.substF (βs.zip (Us.map (FTy.substF θ))) := by
  induction h with
  | var hα =>
    obtain ⟨U, hU'⟩ := lookup_zip_some (β := FTy S) hα hl
    simp only [FTy.substF, hU', Option.getD_some, lookup_zip_map, Option.map_some]
  | base => rfl
  | arr _ _ ih ih' =>
    simp only [FTy.substF, FTy.substFL_eq, List.map_map, ih']
    rw [show List.map (FTy.substF θ ∘ FTy.substF (βs.zip Us)) _ = _ from List.map_congr_left ih]
  | prod _ ih =>
    simp only [FTy.substF, FTy.substFL_eq, List.map_map]
    exact congrArg FTy.prod (List.map_congr_left ih)

theorem FVIn.free {βs : List Name} {T : FTy S} (h : FVIn βs T) {α : Name} (hf : T.Free α) : α ∈ βs := by
  induction h with
  | var h => cases hf; exact h
  | base => cases hf
  | arr _ _ ih ih' =>
    cases hf with
    | arrL hm hf => exact ih _ hm hf
    | arrR hf => exact ih' hf
  | prod _ ih => cases hf with | prod hm hf => exact ih _ hm hf

/-! ## The image of types is closed and commutes with substitution -/

/-- Every entry is over its own parameters. -/
structure IEnv.Closed (E : IEnv S) : Prop where
  s : ∀ O βs Ts, E.s.lookup O = some (βs, Ts) → ∀ T ∈ Ts, FVIn βs T
  c : ∀ C βs Rs, E.c.lookup C = some (βs, Rs) → ∀ R ∈ Rs, FVIn βs R

theorem tyImg_vin {E : IEnv S} (hE : E.Closed) {αs : List Name} {τ : Ty S} (h : VIn αs τ) :
    FVIn αs (tyImg E τ) := by
  induction h with
  | var h => exact .var h
  | atom => exact .base
  | @str O =>
    simp only [tyImg]
    split
    · next Ts he => exact .prod (fun T hT => (hE.s _ _ _ he T hT).mono (fun _ h => by cases h))
    · exact .prod (fun _ h => by cases h)
  | @app O σs _ ih =>
    simp only [tyImg]
    split
    · next βs Ts he =>
      split
      · next hl =>
        refine .prod (fun T hT => ?_)
        obtain ⟨T', hT', rfl⟩ := List.mem_map.1 hT
        refine (hE.s _ _ _ he T' hT').substF (fun U hU => ?_) (by rw [tyImgL_eq]; simp [hl])
        rw [tyImgL_eq] at hU
        obtain ⟨σ, hσ, rfl⟩ := List.mem_map.1 hU
        exact ih σ hσ
      · exact .prod (fun _ h => by cases h)
    · exact .prod (fun _ h => by cases h)

/-- `⟦τ[σ̄/ᾱ]⟧ = ⟦τ⟧[⟦σ̄⟧/ᾱ]`. -/
theorem tyImg_subst {E : IEnv S} (hE : E.Closed) {αs : List Name} {σs : List (Ty S)}
    (hl : σs.length = αs.length) {τ : Ty S} (h : VIn αs τ) :
    tyImg E (τ.subst (TSubst.mk αs σs)) = (tyImg E τ).substF (αs.zip (σs.map (tyImg E))) := by
  induction h with
  | var hα =>
    obtain ⟨σ, hσ⟩ := lookup_zip_some (β := Ty S) hα hl
    simp only [Ty.subst, TSubst.mk, hσ, Option.getD_some, tyImg, FTy.substF, lookup_zip_map,
      Option.map_some]
  | atom => rfl
  | @str O =>
    simp only [Ty.subst, tyImg]
    split
    · next Ts he =>
      simp only [FTy.substF, FTy.substFL_eq]
      rw [List.map_congr_left (fun T hT => (hE.s _ _ _ he T hT).subst_nil), List.map_id']
    · rfl
  | @app O σs' _ ih =>
    simp only [Ty.subst, tyImg, Ty.substL_eq, tyImgL_eq]
    split
    · next βs Ts he =>
      simp only [List.length_map]
      split
      · next hl' =>
        simp only [FTy.substF, FTy.substFL_eq, List.map_map]
        refine congrArg FTy.prod (List.map_congr_left (fun T hT => ?_))
        simp only [Function.comp]
        rw [(hE.s _ _ _ he T hT).subst_comp _ (by simp [hl'])]
        congr 2
        rw [List.map_map]
        exact List.map_congr_left (fun σ hσ => ih σ hσ)
      · rfl
    · rfl

theorem cImg_vin {E : IEnv S} (hE : E.Closed) {αs : List Name} {Q : Constr S} (h : CVIn αs Q) :
    FVIn αs (cImg E Q) := by
  cases Q with
  | concept C σs =>
    simp only [cImg]
    split
    · next βs Rs he =>
      split
      · next hl =>
        refine .prod (fun T hT => ?_)
        obtain ⟨T', hT', rfl⟩ := List.mem_map.1 hT
        refine (hE.c _ _ _ he T' hT').substF (fun U hU => ?_) (by simp [hl])
        obtain ⟨σ, hσ, rfl⟩ := List.mem_map.1 hU
        exact tyImg_vin hE (h σ hσ)
      · exact .prod (fun _ h => by cases h)
    · exact .prod (fun _ h => by cases h)
  | requires ps rs =>
    refine .prod (fun T hT => ?_)
    obtain ⟨r, hr, rfl⟩ := List.mem_map.1 hT
    refine .arr (fun U hU => ?_) (tyImg_vin hE (h.2 r hr))
    obtain ⟨p, hp, rfl⟩ := List.mem_map.1 hU
    exact tyImg_vin hE (h.1 p hp)

theorem cImg_subst {E : IEnv S} (hE : E.Closed) {αs : List Name} {σs : List (Ty S)}
    (hl : σs.length = αs.length) {Q : Constr S} (h : CVIn αs Q) :
    cImg E (Q.subst (TSubst.mk αs σs)) = (cImg E Q).substF (αs.zip (σs.map (tyImg E))) := by
  cases Q with
  | concept C σs' =>
    simp only [Constr.subst, cImg, Ty.substL_eq]
    split
    · next βs Rs he =>
      simp only [List.length_map]
      split
      · next hl' =>
        simp only [FTy.substF, FTy.substFL_eq, List.map_map]
        refine congrArg FTy.prod (List.map_congr_left (fun T hT => ?_))
        simp only [Function.comp]
        rw [(hE.c _ _ _ he T hT).subst_comp _ (by simp [hl'])]
        congr 2
        rw [List.map_map]
        exact List.map_congr_left (fun σ hσ => tyImg_subst hE hl (h σ hσ))
      · rfl
    · rfl
  | requires ps rs =>
    simp only [Constr.subst, cImg, FTy.substF, FTy.substFL_eq, List.map_map]
    refine congrArg FTy.prod (List.map_congr_left (fun r hr => ?_))
    simp only [Function.comp, Req.subst, FTy.substF, FTy.substFL_eq, List.map_map]
    rw [tyImg_subst hE hl (h.2 r hr)]
    congr 1
    exact List.map_congr_left (fun p hp => tyImg_subst hE hl (h.1 p hp))

/-! ## What the image of types satisfies in a program -/

/-- The equations of the image of types in the declarations `Pf`: a struct
is the product of its fields, a struct template applied the product of its
fields at the arguments, a concept the product of its constraints' records at
the arguments.  `env_ok` proves them for the declarations of an admitted
program. -/
structure EnvOK (E : IEnv S) (Pf : List (Decl S)) : Prop where
  closed : E.Closed
  str : ∀ {O : Name} {fs : List (Ty S × Name)} {c : Option (CallOp S)},
    Decl.struct none O fs c ∈ Pf → tyImg E (.str O) = .prod (fs.map fun f => tyImg E f.1)
  app : ∀ {h : Header S} {O : Name} {fs : List (Ty S × Name)} {c : Option (CallOp S)}
    {σs : List (Ty S)}, Decl.struct (some h) O fs c ∈ Pf → σs.length = h.params.length →
    tyImg E (.app O σs) = .prod (fs.map fun f => tyImg E (f.1.subst (TSubst.mk h.params σs)))
  concept : ∀ {αs : List Name} {C : Name} {Qs : List (Constr S)} {σs : List (Ty S)},
    Decl.concept αs C Qs ∈ Pf → σs.length = αs.length →
    cImg E (.concept C σs) = .prod (Qs.map fun Q => cImg E (Q.subst (TSubst.mk αs σs)))

/-- Each declaration is ok in declarations among `Pf`. -/
def WFin (Pf : List (Decl S)) : Prop := ∀ d ∈ Pf, ∃ P', (∀ e, e ∈ P' → e ∈ Pf) ∧ DeclOK P' d

theorem WFin.wf {Pf : List (Decl S)} (h : WFin Pf) : WF Pf := fun d hd =>
  let ⟨P', _, h'⟩ := h d hd; ⟨P', h'⟩

/-- A concept named is declared, at as many types as it has parameters. -/
def CLen (Pf : List (Decl S)) : Constr S → Prop
  | .concept C σs => ∃ αs Qs, Decl.concept αs C Qs ∈ Pf ∧ σs.length = αs.length
  | .requires _ _ => True

theorem QOK.clen {Pf P' : List (Decl S)} (hs : ∀ e, e ∈ P' → e ∈ Pf) {αs : List Name}
    {Q : Constr S} (h : QOK P' αs Q) (θ : TSubst S) : CLen Pf (Q.subst θ) := by
  cases h with
  | concept hc hl _ => exact ⟨_, _, hs _ hc, by simp [Ty.substL_eq, hl]⟩
  | requires _ _ _ => trivial

/-- The hypotheses of the typing theorem. -/
structure TyHyp (Pf : List (Decl S)) (E : IEnv S) (P : List (Decl S)) : Prop where
  env : EnvOK E Pf
  uniq : Unique3 Pf
  wf : WFin Pf
  sub : ∀ d, d ∈ P → d ∈ Pf

/-- The context of the target agrees with the context of FJlt, the
constraints in scope and the declarations before. -/
structure CtxOK (Pf : List (Decl S)) (E : IEnv S) (P : List (Decl S))
    (DR : List (Constr S × TVar)) (Γ : Ctx S) (Ω : TCtx S) : Prop where
  v : ∀ x τ, Γ.lookup x = some τ → Ω.lookup (.loc x) = some (tyImg E τ)
  r : ∀ Q a, (Q, a) ∈ DR → Ω.lookup a = some (cImg E Q) ∧ CLen Pf Q
  g : ∀ i d, P[i]? = some d → Ω.lookup (.glob i) = some (dImg E d)
  k : ∀ Q a, (Q, a) ∈ DR → ∀ x, a ≠ .loc x

section Ctx
variable {Pf : List (Decl S)} {E : IEnv S} {P : List (Decl S)} {DR : List (Constr S × TVar)}

theorem tz_some {β : Type} (g : Ty S → β) (Ω : List (TVar × β)) (x : Name) :
    ∀ (L : List (Name × Ty S)) (τ : Ty S), L.lookup x = some τ →
      (((L.map Prod.fst).map TVar.loc).zip (L.map (g ∘ Prod.snd)) ++ Ω).lookup (.loc x) = some (g τ)
  | [], _, h => nomatch h
  | (y, σ) :: L, τ, h => by
    rw [lookup_cons] at h
    by_cases e : x = y
    · subst e; simp at h; subst h
      exact tlookup_cons_eq _ _ _
    · simp only [e, ↓reduceIte] at h
      simp only [List.map_cons, List.zip_cons_cons, List.cons_append]
      rw [tlookup_cons_ne _ _ (fun h => e (by injection h))]
      exact tz_some g Ω x L τ h

theorem tz_none {β : Type} (g : Ty S → β) (Ω : List (TVar × β)) (x : Name) :
    ∀ (L : List (Name × Ty S)), L.lookup x = none →
      (((L.map Prod.fst).map TVar.loc).zip (L.map (g ∘ Prod.snd)) ++ Ω).lookup (.loc x) = Ω.lookup (.loc x)
  | [], _ => rfl
  | (y, σ) :: L, h => by
    rw [lookup_cons] at h
    by_cases e : x = y
    · simp [e] at h
    · simp only [e, ↓reduceIte] at h
      simp only [List.map_cons, List.zip_cons_cons, List.cons_append]
      rw [tlookup_cons_ne _ _ (fun h => e (by injection h))]
      exact tz_none g Ω x L h

theorem locs_notin {a : TVar} (ha : ∀ x, a ≠ .loc x) (ns : List Name) : ∀ y ∈ ns.map TVar.loc, y ≠ a := by
  intro y hy e
  obtain ⟨n, _, rfl⟩ := List.mem_map.1 hy
  exact ha n e.symm

/-- Variables put in front. -/
theorem CtxOK.push {Γ : Ctx S} {Ω : TCtx S} (h : CtxOK Pf E P DR Γ Ω) (L : List (Name × Ty S)) :
    CtxOK Pf E P DR (L ++ Γ) (((L.map Prod.fst).map TVar.loc).zip (L.map (tyImg E ∘ Prod.snd)) ++ Ω) := by
  refine ⟨fun x τ hx => ?_, fun Q a hm => ?_, fun i d hi => ?_, h.k⟩
  · rw [List.lookup_append] at hx
    cases hL : L.lookup x with
    | some σ =>
      rw [hL] at hx; simp at hx; subst hx
      exact tz_some _ _ x L σ hL
    | none =>
      rw [hL] at hx; simp at hx
      rw [tz_none _ _ x L hL]; exact h.v x τ hx
  · rw [tlookup_zip_notin _ _ _ (locs_notin (h.k Q a hm) _)]; exact h.r Q a hm
  · rw [tlookup_zip_notin _ _ _ (locs_notin (fun x e => by cases e) _)]; exact h.g i d hi

theorem CtxOK.congr {Γ Γ' : Ctx S} {Ω : TCtx S} (h : CtxOK Pf E P DR Γ Ω)
    (hΓ : ∀ x, Γ'.lookup x = Γ.lookup x) : CtxOK Pf E P DR Γ' Ω :=
  ⟨fun x τ hx => h.v x τ (by rw [← hΓ]; exact hx), h.r, h.g, h.k⟩

theorem CtxOK.mono {Γ Γ₀ : Ctx S} {Ω : TCtx S} (h : CtxOK Pf E P DR Γ Ω)
    (hΓ : ∀ x τ, Γ₀.lookup x = some τ → Γ.lookup x = some τ) : CtxOK Pf E P DR Γ₀ Ω :=
  ⟨fun x τ hx => h.v x τ (hΓ x τ hx), h.r, h.g, h.k⟩

theorem ctx_fst (ps : List (Param S)) : ((ctx ps).map Prod.fst).map TVar.loc = locs ps := by
  simp [ctx, locs, List.map_map]

theorem ctx_snd {β : Type} (g : Ty S → β) (ps : List (Param S)) :
    (ctx ps).map (g ∘ Prod.snd) = ps.map (fun p => g p.ty) := by
  simp [ctx, List.map_map]

theorem fieldIdx_get {α : Type} (g : Ty S → α) {y : Name} {τ : Ty S} {k : Nat} :
    ∀ {fs : List (Ty S × Name)}, fieldIdx fs y = some k → fieldTy fs y = some τ →
      (fs.map fun f => g f.1)[k]? = some (g τ)
  | [], h, _ => nomatch h
  | f :: fs, hk, ht => by
    simp only [fieldIdx, fieldTy] at hk ht
    by_cases e : f.2 = y
    · simp [e] at hk ht; subst hk; subst ht; simp
    · simp only [e, ↓reduceIte] at hk ht
      obtain ⟨k', hk', rfl⟩ := Option.map_eq_some_iff.1 hk
      simpa using fieldIdx_get g hk' ht

theorem tyL_projs {Ω : TCtx S} {t : Tm S} {α : Type} {fs : List α} {g : α → FTy S}
    (h : HasTy Ω t (.prod (fs.map g))) : HasTyL Ω (projs fs.length t) (fs.map g) := by
  have := hasTyL_projs h; rwa [List.length_map] at this

end Ctx

/-! ## Every image is well typed -/

section Typing
variable {Pf : List (Decl S)} {E : IEnv S} {P : List (Decl S)} {DR : List (Constr S × TVar)}

theorem ty_n (H : TyHyp Pf E P) {Γ : Ctx S} {Ω : TCtx S} (hC : CtxOK Pf E P DR Γ Ω)
    {Q : Constr S} {t : Tm S} (h : NTr P DR Q t) : HasTy Ω t (cImg E Q) ∧ CLen Pf Q := by
  induction h with
  | here hm => exact ⟨.var (hC.r _ _ hm).1, (hC.r _ _ hm).2⟩
  | @unfold C σs αs Qs Q Q' k t _ hc hk he ih =>
    obtain ⟨ht, αs', Qs', hc', hl⟩ := ih
    obtain ⟨rfl, rfl⟩ := H.uniq.concept (H.sub _ hc) hc'
    rw [H.env.concept (H.sub _ hc) hl] at ht
    refine ⟨.proj ht (by simp [List.getElem?_map, hk, he]), ?_⟩
    obtain ⟨P'', hs, hd⟩ := H.wf _ (H.sub _ hc)
    cases hd with
    | D_Concept _ hQ => rw [he]; exact (hQ Q (List.mem_of_getElem? hk)).clen hs _

/-- The image of a conversion has the image of the type converted to. -/
theorem ty_convTm {Ω : TCtx S} {t : Tm S} {τ' τ : Ty S} (hc : Casts τ' τ)
    (ht : HasTy Ω t (tyImg E τ')) : HasTy Ω (convTm τ t) (tyImg E τ) := by
  cases hc with
  | atom h => exact .cast h ht
  | var => exact ht
  | str => exact ht
  | app => exact ht

mutual
theorem ty_e (H : TyHyp Pf E P) {Γ : Ctx S} {e : Expr S} {τ : Ty S} {t : Tm S}
    (h : Tr P DR Γ e τ t) : ∀ {Ω : TCtx S}, CtxOK Pf E P DR Γ Ω → HasTy Ω t (tyImg E τ) :=
  match h with
  | .var hl => fun hC => .var (hC.v _ _ hl)
  | .const hc => fun _ => by subst hc; exact .const
  | .cid _ _ => fun _ => (S.ofBool_bool _) ▸ .const
  | .un hu he => fun hC => .un hu (ty_e H he hC)
  | .bin hb h₁ h₂ => fun hC => .bin hb (ty_e H h₁ hC) (ty_e H h₂ hC)
  | .pbin hb h₁ h₂ => fun hC => .pbin hb (ty_e H h₁ hC) (ty_e H h₂ hC)
  | .cond h₀ h₁ h₂ => fun hC => .ite (ty_e H h₀ hC) (ty_e H h₁ hC) (ty_e H h₂ hC)
  | .cast he hc => fun hC => ty_convTm hc (ty_e H he hC)
  | @Tr.call _ _ _ _ f ts es τ ps B i As hi hts ha => fun hC => by
    have hg := hC.g i _ hi
    simp only [dImg] at hg
    have hA := ty_args H ha hC
    subst hts
    rw [List.map_map] at hA
    exact .app (.var hg) hA
  | @Tr.use _ _ _ _ f ts es τ' τ αs Qs ps B σs i Rs As hi hlen hQ hts ha hτ => fun hC => by
    have hg := hC.g i _ hi
    simp only [dImg] at hg
    obtain ⟨_, hQw, hpw, hτw⟩ := wf_template H.wf.wf (H.sub _ (List.mem_of_getElem? hi))
    have hcl := H.env.closed
    have hT := HasTy.tapp (Us := σs.map (tyImg E)) (.var hg) (by simpa using hlen)
    simp only [FTy.substF, FTy.substFL_eq, List.map_map] at hT
    have e1 : List.map (FTy.substF (αs.zip (σs.map (tyImg E))) ∘ cImg E) Qs =
        (Qs.map (Constr.subst (TSubst.mk αs σs))).map (cImg E) := by
      rw [List.map_map]
      exact List.map_congr_left (fun Q hm => (cImg_subst hcl hlen (hQw Q hm).cvin).symm)
    have e2 : List.map (FTy.substF (αs.zip (σs.map (tyImg E))) ∘ fun p => tyImg E p.ty) ps =
        ts.map (tyImg E) := by
      rw [hts, List.map_map]
      exact List.map_congr_left (fun p hm => (tyImg_subst hcl hlen (hpw p hm).vin).symm)
    rw [e1, e2, ← tyImg_subst hcl hlen hτw.vin, ← hτ] at hT
    exact .app (.app hT (ty_entall H hQ hC)) (ty_args H ha hC)
  | @Tr.req _ _ _ _ _ ps rs r τ es j tq As hN hj ha he => fun hC => by
    obtain ⟨hq, _⟩ := ty_n H hC hN
    simp only [cImg] at hq
    have hA := ty_args H ha hC
    rw [List.map_map] at hA
    exact .app (.proj hq (by simp [List.getElem?_map, hj])) hA
  | @Tr.conv _ _ _ _ _ ps rs r τ es j tq As hN hj ha he => fun hC => by
    obtain ⟨hq, _⟩ := ty_n H hC hN
    simp only [cImg] at hq
    have hA := ty_args H ha hC
    rw [List.map_map] at hA
    exact .app (.proj hq (by simp [List.getElem?_map, hj])) hA
  | @Tr.ocall _ _ _ _ O e es fs τ ps B i t As he hi ha => fun hC => by
    have hg := hC.g i _ hi
    simp only [dImg] at hg
    have ht := ty_e H he hC
    rw [H.env.str (H.sub _ (List.mem_of_getElem? hi))] at ht
    have hA := ty_args H ha hC
    rw [List.map_map] at hA
    exact .app (.var hg) (hA.append (tyL_projs ht))
  | @Tr.ouse _ _ _ _ O σs e es αs Qs fs τ τ' ps B i t Rs As he hi hlen hQ ha hτ => fun hC => by
    have hm := List.mem_of_getElem? hi
    have hg := hC.g i _ hi
    simp only [dImg] at hg
    obtain ⟨_, hQw, hfw, hcw⟩ := wf_struct_t H.wf.wf (H.sub _ hm)
    obtain ⟨hpw, hτw⟩ := hcw τ ps B rfl
    have hcl := H.env.closed
    have hT := HasTy.tapp (Us := σs.map (tyImg E)) (.var hg) (by simpa using hlen)
    simp only [FTy.substF, FTy.substFL_eq, List.map_map, List.map_append] at hT
    have e1 : List.map (FTy.substF (αs.zip (σs.map (tyImg E))) ∘ cImg E) Qs =
        (Qs.map (Constr.subst (TSubst.mk αs σs))).map (cImg E) := by
      rw [List.map_map]
      exact List.map_congr_left (fun Q hm => (cImg_subst hcl hlen (hQw Q hm).cvin).symm)
    have e2 : List.map (FTy.substF (αs.zip (σs.map (tyImg E))) ∘ fun p => tyImg E p.ty) ps =
        (ps.map (fun p => p.ty.subst (TSubst.mk αs σs))).map (tyImg E) := by
      rw [List.map_map]
      exact List.map_congr_left (fun p hm => (tyImg_subst hcl hlen (hpw p hm).vin).symm)
    have e3 : List.map (FTy.substF (αs.zip (σs.map (tyImg E))) ∘ fun f => tyImg E f.1) fs =
        fs.map (fun f => tyImg E (f.1.subst (TSubst.mk αs σs))) :=
      List.map_congr_left (fun f hm => (tyImg_subst hcl hlen (hfw f hm).vin).symm)
    rw [e1, e2, e3, ← tyImg_subst hcl hlen hτw.vin, ← hτ] at hT
    have ht := ty_e H he hC
    rw [H.env.app (H.sub _ hm) hlen] at ht
    exact .app (.app hT (ty_entall H hQ hC)) ((ty_args H ha hC).append (tyL_projs ht))
  | @Tr.agg _ _ _ _ O es fs c As hm ha => fun hC => by
    rw [H.env.str (H.sub _ hm)]
    have hA := ty_args H ha hC
    rw [List.map_map] at hA
    exact .tuple hA
  | @Tr.aggUse _ _ _ _ O σs es αs Qs fs c Rs As hm hlen _ ha => fun hC => by
    rw [H.env.app (h := ⟨αs, Qs⟩) (H.sub _ hm) hlen]
    have hA := ty_args H ha hC
    rw [List.map_map] at hA
    exact .tuple hA
  | @Tr.mem _ _ _ _ O e y fs c τ k t he hm hy hk => fun hC => by
    have ht := ty_e H he hC
    rw [H.env.str (H.sub _ hm)] at ht
    exact .proj ht (fieldIdx_get (tyImg E) hk hy)
  | @Tr.memUse _ _ _ _ O σs e y hd fs c τ τ' k t he hm hlen hy hk hτ => fun hC => by
    have ht := ty_e H he hC
    rw [H.env.app (H.sub _ hm) hlen] at ht
    subst hτ
    exact .proj ht (fieldIdx_get (fun τ => tyImg E (τ.subst (TSubst.mk hd.params σs))) hk hy)
termination_by structural h

theorem ty_args (H : TyHyp Pf E P) {Γ : Ctx S} {es : List (Expr S)} {τs : List (Ty S)}
    {As : List (Tm S)} (h : TrArgs P DR Γ es τs As) :
    ∀ {Ω : TCtx S}, CtxOK Pf E P DR Γ Ω → HasTyL Ω As (τs.map (tyImg E)) :=
  match h with
  | .nil => fun _ => .nil
  | .cons he hs => fun hC => .cons (ty_e H he hC) (ty_args H hs hC)
termination_by structural h

theorem ty_ent (H : TyHyp Pf E P) {Q : Constr S} {t : Tm S} (h : TrEnt P DR Q t) :
    ∀ {Γ : Ctx S} {Ω : TCtx S}, CtxOK Pf E P DR Γ Ω → HasTy Ω t (cImg E Q) :=
  match h with
  | .named hN => fun hC => (ty_n H hC hN).1
  | @TrEnt.concept _ _ _ C σs αs Qs Rs hc hl hs => fun hC => by
    rw [H.env.concept (H.sub _ hc) hl]
    have := ty_entall H hs hC
    rw [List.map_map] at this
    exact .tuple this
  | @TrEnt.req _ _ _ ps rs Fs hr => fun hC => .tuple (ty_reqs H hr ps rfl hC)
termination_by structural h

theorem ty_entall (H : TyHyp Pf E P) {Qs : List (Constr S)} {Rs : List (Tm S)}
    (h : TrEntAll P DR Qs Rs) :
    ∀ {Γ : Ctx S} {Ω : TCtx S}, CtxOK Pf E P DR Γ Ω → HasTyL Ω Rs (Qs.map (cImg E)) :=
  match h with
  | .nil => fun _ => .nil
  | .cons he hs => fun hC => .cons (ty_ent H he hC) (ty_entall H hs hC)
termination_by structural h

theorem ty_reqs (H : TyHyp Pf E P) {Γ : Ctx S} {rs : List (Req S)} {Fs : List (Tm S)}
    (h : TrReqs P DR Γ rs Fs) : ∀ (ps : List (Param S)), Γ = ctx ps →
    ∀ {Γ' : Ctx S} {Ω : TCtx S}, CtxOK Pf E P DR Γ' Ω →
      HasTyL Ω (Fs.map (.lam (locs ps)))
        (rs.map fun r => .arr (ps.map fun p => tyImg E p.ty) (tyImg E r.ty)) :=
  match h with
  | .nil => fun _ _ _ _ _ => .nil
  | .cons hF hs => fun ps hΓ _ _ hC => by
    have hC' := ((hC.push (ctx ps)).mono (Γ₀ := ctx ps) (fun x τ hx => by
      rw [List.lookup_append, hx]; rfl))
    rw [ctx_fst, ctx_snd] at hC'
    rw [← hΓ] at hC'
    exact .cons (.lam (by simp [locs]) (ty_e H hF hC')) (ty_reqs H hs ps hΓ hC)
  | .conv hF hc hs => fun ps hΓ _ _ hC => by
    have hC' := ((hC.push (ctx ps)).mono (Γ₀ := ctx ps) (fun x τ hx => by
      rw [List.lookup_append, hx]; rfl))
    rw [ctx_fst, ctx_snd] at hC'
    rw [← hΓ] at hC'
    exact .cons (.lam (by simp [locs]) (ty_convTm hc.casts (ty_e H hF hC'))) (ty_reqs H hs ps hΓ hC)
termination_by structural h
end

theorem ty_step (H : TyHyp Pf E P) {Γ : Ctx S} {x : Name} {st : Step S} {τ : Ty S} {t : Tm S}
    (h : TrStep P DR Γ x st τ t) {Ω : TCtx S} (hC : CtxOK Pf E P DR Γ Ω) : HasTy Ω t (tyImg E τ) := by
  cases h with
  | assign he => exact ty_e H he hC
  | ite h₀ h₁ h₂ => exact .ite (ty_e H h₀ hC) (ty_e H h₁ hC) (ty_e H h₂ hC)

theorem ty_body (H : TyHyp Pf E P) {Γ : Ctx S} {B : Body S} {τ : Ty S} {t : Tm S}
    (h : TrBody P DR Γ B τ t) : ∀ {Ω : TCtx S}, CtxOK Pf E P DR Γ Ω → HasTy Ω t (tyImg E τ) := by
  induction h with
  | @decl Γ σ x e B τ te tB he _ ih =>
    intro Ω hC
    exact .app (.lam rfl (ih (hC.push [(x, σ)]))) (.cons (ty_e H he hC) .nil)
  | ret he => intro Ω hC; exact ty_e H he hC
  | branch h₀ h₁ h₂ => intro Ω hC; exact .ite (ty_e H h₀ hC) (ty_e H h₁ hC) (ty_e H h₂ hC)
  | @loop Γ i n x st τ ts hn hx hs =>
    intro Ω hC
    have hC' := (hC.push [(i, .atom S.size), (x, τ)]).mono (Γ₀ := (i, .atom S.size) :: Γ)
      (fun y τ' hy => by
        simp only [List.cons_append, List.nil_append]
        rw [lookup_cons] at hy ⊢
        by_cases e : y = i
        · simpa [e] using hy
        · simp only [e, ↓reduceIte] at hy ⊢
          rw [lookup_cons]
          by_cases e' : y = x
          · subst e'; rw [hx] at hy; simpa using hy
          · simpa [e'] using hy)
    exact .iter (.var (hC.v _ _ hn)) (.var (hC.v _ _ hx)) (.lam rfl (ty_step H hs hC'))

end Typing

/-! ## Declarations and the program -/

section Decls
variable {Pf : List (Decl S)} {E : IEnv S}

theorem qz_lookup {β : Type} (g : Constr S → β) (Ω : List (TVar × β)) {Q : Constr S} {a : TVar} :
    ∀ (k : Nat) (Qs : List (Constr S)), (Q, a) ∈ Qs.zip (qvars k Qs) →
      ((qvars k Qs).zip (Qs.map g) ++ Ω).lookup a = some (g Q)
  | _, [], h => nomatch h
  | k, Q' :: Qs, h => by
    simp only [qvars, List.zip_cons_cons, List.mem_cons, Prod.mk.injEq] at h
    simp only [qvars, List.map_cons, List.zip_cons_cons, List.cons_append]
    rcases h with ⟨rfl, rfl⟩ | h
    · exact tlookup_cons_eq _ _ _
    · obtain ⟨j, hj, rfl⟩ := qvars_mem (List.of_mem_zip h).2
      rw [tlookup_cons_ne _ _ (fun e => by injection e; omega)]
      exact qz_lookup g Ω (k + 1) Qs h

/-- The type of a declaration's image has no free variable. -/
theorem dImg_closed (hcl : E.Closed) {P' : List (Decl S)} {d : Decl S} (hok : DeclOK P' d)
    (α : Name) : ¬ (dImg E d).Free α := by
  intro hf
  cases hok with
  | D_Concept => simp only [dImg] at hf; cases hf with | prod hm _ => exact nomatch hm
  | D_Fun hps hτ _ =>
    simp only [dImg] at hf
    have := (FVIn.arr (fun U hU => by
      obtain ⟨p, hp, rfl⟩ := List.mem_map.1 hU; exact tyImg_vin hcl (hps p hp).vin)
      (tyImg_vin hcl hτ.vin)).free hf
    exact nomatch this
  | D_Template _ hQ hps hτ _ =>
    simp only [dImg] at hf
    cases hf with
    | all hn hf =>
      exact hn ((FVIn.arr (fun U hU => by
        obtain ⟨Q, hQm, rfl⟩ := List.mem_map.1 hU; exact cImg_vin hcl (hQ Q hQm).cvin)
        (.arr (fun U hU => by
          obtain ⟨p, hp, rfl⟩ := List.mem_map.1 hU; exact tyImg_vin hcl (hps p hp).vin)
          (tyImg_vin hcl hτ.vin))).free hf)
  | D_Struct hfs hc =>
    cases hc with
    | none => simp only [dImg] at hf; cases hf with | prod hm _ => exact nomatch hm
    | some hps hτ _ =>
      simp only [dImg] at hf
      have := (FVIn.arr (fun U hU => by
        rcases List.mem_append.1 hU with hU | hU
        · obtain ⟨p, hp, rfl⟩ := List.mem_map.1 hU; exact tyImg_vin hcl (hps p hp).vin
        · obtain ⟨f, hf, rfl⟩ := List.mem_map.1 hU; exact tyImg_vin hcl (hfs f hf).vin)
        (tyImg_vin hcl hτ.vin)).free hf
      exact nomatch this
  | D_StructTemplate _ hQ hfs hc =>
    cases hc with
    | none => simp only [dImg] at hf; cases hf with | prod hm _ => exact nomatch hm
    | some hps hτ _ =>
      simp only [dImg] at hf
      cases hf with
      | all hn hf =>
        exact hn ((FVIn.arr (fun U hU => by
          obtain ⟨Q, hQm, rfl⟩ := List.mem_map.1 hU; exact cImg_vin hcl (hQ Q hQm).cvin)
          (.arr (fun U hU => by
            rcases List.mem_append.1 hU with hU | hU
            · obtain ⟨p, hp, rfl⟩ := List.mem_map.1 hU; exact tyImg_vin hcl (hps p hp).vin
            · obtain ⟨f, hf, rfl⟩ := List.mem_map.1 hU; exact tyImg_vin hcl (hfs f hf).vin)
            (tyImg_vin hcl hτ.vin))).free hf)

/-- **A declaration's image has the type of the declaration**, in a context
that gives each declaration before it its type and whose types are closed. -/
theorem ty_decl {P : List (Decl S)} (H : TyHyp Pf E P) {d : Decl S} {td : Tm S} (hd : DTr P d td)
    (hok : DeclOK P d) {Ω : TCtx S}
    (hg : ∀ i d, P[i]? = some d → Ω.lookup (.glob i) = some (dImg E d))
    (hcl : ∀ a U, (a, U) ∈ Ω → ∀ α, ¬ U.Free α) : HasTy Ω td (dImg E d) := by
  have base : CtxOK Pf E P [] [] Ω := ⟨(fun _ _ h => by cases h), (fun _ _ h => by cases h), hg,
    (fun _ _ h => by cases h)⟩
  cases hd with
  | @fn τ f ps B t hB =>
    have hC := (base.push (ctx ps)).mono (Γ₀ := ctx ps) (fun x τ hx => by rw [List.append_nil]; exact hx)
    rw [ctx_fst, ctx_snd] at hC
    exact .lam (by simp [locs]) (ty_body H hB hC)
  | @tmpl αs Qs τ f ps B t hB =>
    cases hok with
    | D_Template _ hQ _ _ _ =>
      have hR : CtxOK Pf E P (Qs.zip (qvars 0 Qs)) [] ((qvars 0 Qs).zip (Qs.map (cImg E)) ++ Ω) :=
        ⟨(fun _ _ h => by cases h),
         (fun Q a hm => ⟨qz_lookup _ _ 0 Qs hm,
           (by have := (hQ Q (List.of_mem_zip hm).1).clen H.sub []; rwa [Constr.subst_nil] at this)⟩),
         (fun i d hi => by
           rw [tlookup_zip_notin _ _ _ (fun x hx e => qvars_glob x hx i e)]; exact hg i d hi),
         qvars_notloc⟩
      have hC := (hR.push (ctx ps)).mono (Γ₀ := ctx ps) (fun x τ hx => by rw [List.append_nil]; exact hx)
      rw [ctx_fst, ctx_snd] at hC
      refine .tlam (fun α _ a U hm => hcl a U hm α) (.lam (by simp [qvars_length]) (.lam (by simp [locs]) ?_))
      exact ty_body H hB hC
  | @strct O fs τ ps B t hB =>
    have hC := (base.push (ctx ps ++ fieldCtx fs)).mono (Γ₀ := ctx ps ++ fieldCtx fs)
      (fun x τ hx => by rw [List.append_nil]; exact hx)
    have e1 : (((ctx ps ++ fieldCtx fs).map Prod.fst).map TVar.loc) = locs ps ++ flocs fs := by
      simp only [ctx, fieldCtx, locs, flocs, List.map_append, List.map_map]; rfl
    have e2 : (ctx ps ++ fieldCtx fs).map (tyImg E ∘ Prod.snd) =
        ps.map (fun p => tyImg E p.ty) ++ fs.map (fun f => tyImg E f.1) := by
      simp only [ctx, fieldCtx, List.map_append, List.map_map]; rfl
    rw [e1, e2] at hC
    exact .lam (by simp [locs, flocs]) (ty_body H hB hC)
  | @strctT αs Qs O fs τ ps B t hB =>
    cases hok with
    | D_StructTemplate _ hQ _ _ =>
      have hR : CtxOK Pf E P (Qs.zip (qvars 0 Qs)) [] ((qvars 0 Qs).zip (Qs.map (cImg E)) ++ Ω) :=
        ⟨(fun _ _ h => by cases h),
         (fun Q a hm => ⟨qz_lookup _ _ 0 Qs hm,
           (by have := (hQ Q (List.of_mem_zip hm).1).clen H.sub []; rwa [Constr.subst_nil] at this)⟩),
         (fun i d hi => by
           rw [tlookup_zip_notin _ _ _ (fun x hx e => qvars_glob x hx i e)]; exact hg i d hi),
         qvars_notloc⟩
      have hC := (hR.push (ctx ps ++ fieldCtx fs)).mono (Γ₀ := ctx ps ++ fieldCtx fs)
        (fun x τ hx => by rw [List.append_nil]; exact hx)
      have e1 : (((ctx ps ++ fieldCtx fs).map Prod.fst).map TVar.loc) = locs ps ++ flocs fs := by
        simp only [ctx, fieldCtx, locs, flocs, List.map_append, List.map_map]; rfl
      have e2 : (ctx ps ++ fieldCtx fs).map (tyImg E ∘ Prod.snd) =
          ps.map (fun p => tyImg E p.ty) ++ fs.map (fun f => tyImg E f.1) := by
        simp only [ctx, fieldCtx, List.map_append, List.map_map]; rfl
      rw [e1, e2] at hC
      refine .tlam (fun α _ a U hm => hcl a U hm α)
        (.lam (by simp [qvars_length]) (.lam (by simp [locs, flocs]) ?_))
      exact ty_body H hB hC
  | concept => exact .tuple .nil
  | @struct0 h O fs => cases h <;> exact .tuple .nil

theorem snoc_ind {α : Type} {motive : List α → Prop} (nil : motive [])
    (append_singleton : ∀ l a, motive l → motive (l ++ [a])) : ∀ l, motive l := by
  intro l
  rw [← List.reverse_reverse l]
  induction l.reverse with
  | nil => exact nil
  | cons a l ih => rw [List.reverse_cons]; exact append_singleton _ a ih

/-- The context of the declarations' types, in the order of the let chain. -/
def gtyAux (E : IEnv S) : Nat → TCtx S → List (Decl S) → TCtx S
  | _, Ω, [] => Ω
  | k, Ω, d :: ds => gtyAux E (k + 1) ((.glob k, dImg E d) :: Ω) ds

def gty (E : IEnv S) (P : List (Decl S)) : TCtx S := gtyAux E 0 [] P

theorem gtyAux_snoc (d : Decl S) : ∀ (ds : List (Decl S)) (k : Nat) (Ω : TCtx S),
    gtyAux E k Ω (ds ++ [d]) = (.glob (k + ds.length), dImg E d) :: gtyAux E k Ω ds
  | [], k, Ω => by simp [gtyAux]
  | d' :: ds, k, Ω => by
    simp only [List.cons_append, gtyAux]
    rw [gtyAux_snoc d ds (k + 1)]
    simp only [List.length_cons]
    rw [show k + 1 + ds.length = k + (ds.length + 1) by omega]

theorem gty_snoc (P : List (Decl S)) (d : Decl S) :
    gty E (P ++ [d]) = (.glob P.length, dImg E d) :: gty E P := by
  simp [gty, gtyAux_snoc]

theorem gty_lookup : ∀ (P : List (Decl S)) (i : Nat), (gty E P).lookup (.glob i) = P[i]?.map (dImg E) := by
  intro P
  induction P using snoc_ind with
  | nil => intro i; rfl
  | append_singleton P d ih =>
    intro i
    rw [gty_snoc]
    by_cases e : i = P.length
    · subst e; rw [tlookup_cons_eq]; simp
    · rw [tlookup_cons_ne _ _ (fun h => e (by injection h)), ih]
      rcases Nat.lt_or_gt_of_ne e with h | h
      · rw [List.getElem?_append_left h]
      · rw [List.getElem?_eq_none (by omega), List.getElem?_eq_none (by simp; omega)]

theorem gty_mem : ∀ (P : List (Decl S)) (a : TVar) (U : FTy S), (a, U) ∈ gty E P → ∃ d ∈ P, U = dImg E d := by
  intro P
  induction P using snoc_ind with
  | nil => intro a U h; cases h
  | append_singleton P d ih =>
    intro a U h
    rw [gty_snoc] at h
    rcases List.mem_cons.1 h with h | h
    · injection h with _ h; exact ⟨d, by simp, h⟩
    · obtain ⟨d', hd', e⟩ := ih a U h; exact ⟨d', List.mem_append_left _ hd', e⟩

/-- **The program's let chain is well typed**: a term typed in the context of
the declarations' types is, closed by the chain of their images, typed at the
same type. -/
theorem ty_chain (hE : EnvOK E Pf) (hU : Unique3 Pf) (hW : WFin Pf) :
    ∀ {P : List (Decl S)} {tds : List (Tm S)}, DTrs P tds → (∀ d, d ∈ P → d ∈ Pf) → DeclsOK [] P →
    (∀ (a : TVar) (U : FTy S), (a, U) ∈ gty E P → ∀ α, ¬ U.Free α) ∧
    ∀ (t : Tm S) (T : FTy S), HasTy (gty E P) t T → HasTy [] (letChain 0 tds t) T
  | _, _, .nil, _, _ => ⟨(fun _ _ h => by cases h), (fun _ _ h => h)⟩
  | _, _, @DTrs.snoc _ P tds d td hs hd, hsub, hok => by
    obtain ⟨hok₁, hok₂⟩ := declsOK_snoc [] P d hok
    simp only [List.nil_append] at hok₂
    have hsubP : ∀ e, e ∈ P → e ∈ Pf := fun e h => hsub e (List.mem_append_left _ h)
    obtain ⟨hcl, ih⟩ := ty_chain hE hU hW hs hsubP hok₁
    have H : TyHyp Pf E P := ⟨hE, hU, hW, hsubP⟩
    have htd := ty_decl H hd hok₂ (fun i d hi => by rw [gty_lookup, hi]; rfl) hcl
    refine ⟨fun a U hm α => ?_, fun t T ht => ?_⟩
    · rw [gty_snoc] at hm
      rcases List.mem_cons.1 hm with hm | hm
      · injection hm with _ e; subst e; exact dImg_closed hE.closed hok₂ α
      · exact hcl a U hm α
    · rw [letChain_snoc, Nat.zero_add]
      apply ih
      rw [gty_snoc, ← hs.length] at ht
      exact .app (.lam (Ts := [dImg E d]) rfl ht) (.cons htd .nil)

end Decls

/-! ## The image of types in an admitted program -/

section Env

/-- `E'` extends `E` by entries at the end. -/
def IEnv.Le (E E' : IEnv S) : Prop := (∃ l, E'.s = E.s ++ l) ∧ ∃ l, E'.c = E.c ++ l

theorem IEnv.Le.refl (E : IEnv S) : E.Le E := ⟨⟨[], by simp⟩, ⟨[], by simp⟩⟩

theorem IEnv.Le.trans {E₁ E₂ E₃ : IEnv S} (h₁ : E₁.Le E₂) (h₂ : E₂.Le E₃) : E₁.Le E₃ := by
  obtain ⟨⟨l₁, e₁⟩, ⟨m₁, f₁⟩⟩ := h₁
  obtain ⟨⟨l₂, e₂⟩, ⟨m₂, f₂⟩⟩ := h₂
  exact ⟨⟨l₁ ++ l₂, by rw [e₂, e₁, List.append_assoc]⟩, ⟨m₁ ++ m₂, by rw [f₂, f₁, List.append_assoc]⟩⟩

theorem IEnv.le_add (E : IEnv S) (d : Decl S) : E.Le (E.add d) := by
  cases d with
  | concept => exact ⟨⟨[], by simp [IEnv.add]⟩, ⟨_, rfl⟩⟩
  | func => exact IEnv.Le.refl E
  | struct => exact ⟨⟨_, rfl⟩, ⟨[], by simp [IEnv.add]⟩⟩

theorem IEnv.le_foldl : ∀ (P : List (Decl S)) (E : IEnv S), E.Le (P.foldl IEnv.add E)
  | [], E => IEnv.Le.refl E
  | d :: P, E => (E.le_add d).trans (IEnv.le_foldl P (E.add d))

theorem lookup_app_some {β : Type} {l l' : List (Name × β)} {x : Name} {b : β}
    (h : l.lookup x = some b) : (l ++ l').lookup x = some b := by
  rw [List.lookup_append, h]; rfl

/-- Every struct and concept of `P` has an entry. -/
def IEnv.Covers (E : IEnv S) (P : List (Decl S)) : Prop :=
  (∀ h O fs c, Decl.struct h O fs c ∈ P → ∃ e, E.s.lookup O = some e) ∧
  ∀ αs C Qs, Decl.concept αs C Qs ∈ P → ∃ e, E.c.lookup C = some e

theorem IEnv.Covers.le {E E' : IEnv S} {P : List (Decl S)} (h : E.Covers P) (hl : E.Le E') :
    E'.Covers P := by
  obtain ⟨⟨l, e⟩, ⟨m, f⟩⟩ := hl
  exact ⟨fun h' O fs c hm => let ⟨x, hx⟩ := h.1 h' O fs c hm; ⟨x, by rw [e]; exact lookup_app_some hx⟩,
    fun αs C Qs hm => let ⟨x, hx⟩ := h.2 αs C Qs hm; ⟨x, by rw [f]; exact lookup_app_some hx⟩⟩

theorem covers_foldl : ∀ (P : List (Decl S)) (E : IEnv S), (P.foldl IEnv.add E).Covers P
  | [], _ => ⟨(fun _ _ _ _ h => nomatch h), (fun _ _ _ h => nomatch h)⟩
  | d :: P, E => by
    have ih := covers_foldl P (E.add d)
    have hd : (E.add d).Covers [d] := by
      refine ⟨fun h O fs c hm => ?_, fun αs C Qs hm => ?_⟩
      · simp at hm; subst hm
        simp only [IEnv.add, List.lookup_append]
        cases E.s.lookup O with
        | some x => exact ⟨x, rfl⟩
        | none => exact ⟨(hps h, fs.map fun f => tyImg E f.1), by simp [List.lookup]⟩
      · simp at hm; subst hm
        simp only [IEnv.add, List.lookup_append]
        cases E.c.lookup C with
        | some x => exact ⟨x, rfl⟩
        | none => exact ⟨(αs, Qs.map (cImg E)), by simp [List.lookup]⟩
    have hd' := hd.le (IEnv.le_foldl P (E.add d))
    exact ⟨fun h O fs c hm => by
        rcases List.mem_cons.1 hm with hm | hm
        · exact hd'.1 h O fs c (by simp [hm])
        · exact ih.1 h O fs c hm,
      fun αs C Qs hm => by
        rcases List.mem_cons.1 hm with hm | hm
        · exact hd'.2 αs C Qs (by simp [hm])
        · exact ih.2 αs C Qs hm⟩

theorem tyImg_ext {E E' : IEnv S} (hl : E.Le E') {P : List (Decl S)} (hc : E.Covers P)
    {αs : List Name} {τ : Ty S} (h : TyOK P αs τ) : tyImg E τ = tyImg E' τ := by
  obtain ⟨⟨l, e⟩, _⟩ := hl
  induction h with
  | var => rfl
  | atom => rfl
  | @str O fs c hm =>
    obtain ⟨x, hx⟩ := hc.1 _ _ _ _ hm
    simp only [tyImg, e, lookup_app_some hx, hx]
  | @app O σs h fs c hm _ _ ih =>
    obtain ⟨x, hx⟩ := hc.1 _ _ _ _ hm
    simp only [tyImg, e, lookup_app_some hx, hx, tyImgL_eq]
    rw [List.map_congr_left ih]

theorem cImg_ext {E E' : IEnv S} (hl : E.Le E') {P : List (Decl S)} (hc : E.Covers P)
    {αs : List Name} {Q : Constr S} (h : QOK P αs Q) : cImg E Q = cImg E' Q := by
  cases h with
  | @concept C σs βs Qs hm _ hσ =>
    obtain ⟨x, hx⟩ := hc.2 _ _ _ hm
    obtain ⟨_, ⟨m, f⟩⟩ := id hl
    simp only [cImg, f, lookup_app_some hx, hx]
    rw [List.map_congr_left (fun σ h => tyImg_ext hl hc (hσ σ h))]
  | requires _ hp hr =>
    simp only [cImg]
    congr 1
    refine List.map_congr_left (fun r h => ?_)
    rw [tyImg_ext hl hc (hr r h).1, List.map_congr_left (fun p h => tyImg_ext hl hc (hp p h))]

/-- Where an entry of the image comes from. -/
theorem lookup_s_foldl {O : Name} {e : List Name × List (FTy S)} :
    ∀ (P : List (Decl S)) (E : IEnv S), (P.foldl IEnv.add E).s.lookup O = some e →
      E.s.lookup O = some e ∨ ∃ (m : Nat) (h : Option (Header S)) (fs : List (Ty S × Name))
        (c : Option (CallOp S)), P[m]? = some (.struct h O fs c) ∧
        e = (hps h, fs.map fun f => tyImg ((P.take m).foldl IEnv.add E) f.1)
  | [], _, h => .inl h
  | d :: P, E, h => by
    rcases lookup_s_foldl P (E.add d) h with h' | ⟨m, h₀, fs, c, hm, he⟩
    · cases d with
      | struct h₀ O' fs c =>
        simp only [IEnv.add, List.lookup_append] at h'
        cases hE : E.s.lookup O with
        | some x => rw [hE] at h'; exact .inl (by simpa using h')
        | none =>
          rw [hE] at h'
          by_cases eq : O = O'
          · subst eq
            simp [List.lookup] at h'
            exact .inr ⟨0, h₀, fs, c, rfl, by rw [← h']; rfl⟩
          · have e' : (O == O') = false := by simpa using eq
            simp [List.lookup, e'] at h'
      | _ => exact .inl h'
    · exact .inr ⟨m + 1, h₀, fs, c, by simpa using hm, by rw [he]; rfl⟩

theorem lookup_c_foldl {C : Name} {e : List Name × List (FTy S)} :
    ∀ (P : List (Decl S)) (E : IEnv S), (P.foldl IEnv.add E).c.lookup C = some e →
      E.c.lookup C = some e ∨ ∃ (m : Nat) (αs : List Name) (Qs : List (Constr S)),
        P[m]? = some (.concept αs C Qs) ∧
        e = (αs, Qs.map (cImg ((P.take m).foldl IEnv.add E)))
  | [], _, h => .inl h
  | d :: P, E, h => by
    rcases lookup_c_foldl P (E.add d) h with h' | ⟨m, αs, Qs, hm, he⟩
    · cases d with
      | concept αs C' Qs =>
        simp only [IEnv.add, List.lookup_append] at h'
        cases hE : E.c.lookup C with
        | some x => rw [hE] at h'; exact .inl (by simpa using h')
        | none =>
          rw [hE] at h'
          by_cases eq : C = C'
          · subst eq
            simp [List.lookup] at h'
            exact .inr ⟨0, αs, Qs, rfl, by rw [← h']; rfl⟩
          · have e' : (C == C') = false := by simpa using eq
            simp [List.lookup, e'] at h'
      | _ => exact .inl h'
    · exact .inr ⟨m + 1, αs, Qs, by simpa using hm, by rw [he]; rfl⟩

theorem closed_foldl : ∀ (pre P : List (Decl S)) (E : IEnv S), E.Closed → DeclsOK pre P →
    (P.foldl IEnv.add E).Closed
  | _, [], _, h, _ => h
  | pre, d :: P, E, h, hok => by
    refine closed_foldl (pre ++ [d]) P (E.add d) ?_ hok.2
    cases hok.1 with
    | D_Concept _ hQ =>
      refine ⟨h.s, fun C βs Rs hl R hR => ?_⟩
      simp only [IEnv.add, List.lookup_append] at hl
      cases hE : E.c.lookup C with
      | some x => rw [hE] at hl; simp at hl; subst hl; exact h.c _ _ _ hE R hR
      | none =>
        rw [hE] at hl
        simp only [Option.none_or, List.lookup] at hl
        split at hl
        · simp at hl; obtain ⟨rfl, rfl⟩ := hl
          obtain ⟨Q, hQ', rfl⟩ := List.mem_map.1 hR
          exact cImg_vin h (hQ Q hQ').cvin
        · simp at hl
    | D_Fun => exact h
    | D_Template => exact h
    | D_Struct hfs _ =>
      refine ⟨fun O βs Ts hl T hT => ?_, h.c⟩
      simp only [IEnv.add, List.lookup_append] at hl
      cases hE : E.s.lookup O with
      | some x => rw [hE] at hl; simp at hl; subst hl; exact h.s _ _ _ hE T hT
      | none =>
        rw [hE] at hl
        simp only [Option.none_or, List.lookup] at hl
        split at hl
        · simp at hl; obtain ⟨rfl, rfl⟩ := hl
          obtain ⟨f, hf, rfl⟩ := List.mem_map.1 hT
          exact tyImg_vin h (hfs f hf).vin
        · simp at hl
    | D_StructTemplate _ _ hfs _ =>
      refine ⟨fun O βs Ts hl T hT => ?_, h.c⟩
      simp only [IEnv.add, List.lookup_append] at hl
      cases hE : E.s.lookup O with
      | some x => rw [hE] at hl; simp at hl; subst hl; exact h.s _ _ _ hE T hT
      | none =>
        rw [hE] at hl
        simp only [Option.none_or, List.lookup] at hl
        split at hl
        · simp at hl; obtain ⟨rfl, rfl⟩ := hl
          obtain ⟨f, hf, rfl⟩ := List.mem_map.1 hT
          exact tyImg_vin h (hfs f hf).vin
        · simp at hl

theorem ienv_take (P : List (Decl S)) (m : Nat) : (ienv (P.take m)).Le (ienv P) := by
  have : ienv P = (P.drop m).foldl IEnv.add (ienv (P.take m)) := by
    rw [show ienv P = ienv (P.take m ++ P.drop m) by rw [List.take_append_drop]]
    simp only [ienv, List.foldl_append]
  rw [this]; exact IEnv.le_foldl _ _

/-- **The image of types meets its equations** in the declarations of a
program whose rules hold and that declares no struct and no concept twice. -/
theorem env_ok {Pf : List (Decl S)} (hok : DeclsOK [] Pf) (hU : Unique3 Pf) : EnvOK (ienv Pf) Pf := by
  have hcl : (ienv Pf).Closed := closed_foldl [] Pf _ ⟨(fun _ _ _ h => nomatch h), (fun _ _ _ h => nomatch h)⟩ hok
  have hcov := covers_foldl Pf ⟨[], []⟩
  refine ⟨hcl, fun {O fs c} hm => ?_, fun {h O fs c σs} hm hl => ?_, fun {αs C Qs σs} hm hl => ?_⟩
  · obtain ⟨e, he⟩ := hcov.1 _ _ _ _ hm
    rcases lookup_s_foldl Pf _ he with h' | ⟨m, h₀, fs₀, c₀, hm₀, rfl⟩
    · exact nomatch h'
    obtain ⟨rfl, rfl, rfl⟩ := hU.struct hm (List.mem_of_getElem? hm₀)
    have hd := declsOK_get [] Pf m _ hok hm₀
    simp only [List.nil_append] at hd
    cases hd with
    | D_Struct hfs _ =>
      have : tyImg (ienv Pf) (.str O) = .prod (fs.map fun f => tyImg (ienv (Pf.take m)) f.1) := by
        simp only [tyImg]; rw [show (ienv Pf).s = (Pf.foldl IEnv.add ⟨[], []⟩).s from rfl, he]; rfl
      rw [this]
      congr 1
      exact List.map_congr_left (fun f hf => tyImg_ext (ienv_take Pf m) (covers_foldl _ _) (hfs f hf))
  · obtain ⟨e, he⟩ := hcov.1 _ _ _ _ hm
    rcases lookup_s_foldl Pf _ he with h' | ⟨m, h₀, fs₀, c₀, hm₀, rfl⟩
    · exact nomatch h'
    obtain ⟨rfl, rfl, rfl⟩ := hU.struct hm (List.mem_of_getElem? hm₀)
    have hd := declsOK_get [] Pf m _ hok hm₀
    simp only [List.nil_append] at hd
    cases hd with
    | @D_StructTemplate αs Qs _ _ _ _ _ hfs _ =>
      have : tyImg (ienv Pf) (.app O σs) = .prod ((fs.map fun f => tyImg (ienv (Pf.take m)) f.1).map
          (FTy.substF (αs.zip (σs.map (tyImg (ienv Pf)))))) := by
        simp only [tyImg]; rw [show (ienv Pf).s = (Pf.foldl IEnv.add ⟨[], []⟩).s from rfl, he]
        simp only [hps, tyImgL_eq, hl.symm, ↓reduceIte]; rfl
      rw [this]
      congr 1
      rw [List.map_map]
      refine List.map_congr_left (fun f hf => ?_)
      simp only [Function.comp]
      rw [tyImg_ext (ienv_take Pf m) (covers_foldl _ _) (hfs f hf), tyImg_subst hcl hl (hfs f hf).vin]
  · obtain ⟨e, he⟩ := hcov.2 _ _ _ hm
    rcases lookup_c_foldl Pf _ he with h' | ⟨m, αs₀, Qs₀, hm₀, rfl⟩
    · exact nomatch h'
    obtain ⟨rfl, rfl⟩ := hU.concept hm (List.mem_of_getElem? hm₀)
    have hd := declsOK_get [] Pf m _ hok hm₀
    simp only [List.nil_append] at hd
    cases hd with
    | D_Concept _ hQ =>
      have : cImg (ienv Pf) (.concept C σs) = .prod ((Qs.map (cImg (ienv (Pf.take m)))).map
          (FTy.substF (αs.zip (σs.map (tyImg (ienv Pf)))))) := by
        simp only [cImg]; rw [show (ienv Pf).c = (Pf.foldl IEnv.add ⟨[], []⟩).c from rfl, he]
        dsimp only; simp only [hl.symm, ↓reduceIte]; rfl
      rw [this]
      congr 1
      rw [List.map_map]
      refine List.map_congr_left (fun Q hQm => ?_)
      simp only [Function.comp]
      rw [cImg_ext (ienv_take Pf m) (covers_foldl _ _) (hQ Q hQm), cImg_subst hcl hl (hQ Q hQm).cvin]

/-- Each declaration of a program whose rules hold is ok in the declarations
before it. -/
theorem wfin_of (Pf : List (Decl S)) (hok : DeclsOK [] Pf) : WFin Pf := by
  intro d hd
  obtain ⟨m, hm⟩ := List.mem_iff_getElem?.1 hd
  have := declsOK_get [] Pf m d hok hm
  simp only [List.nil_append] at this
  exact ⟨_, fun e he => List.mem_of_mem_take he, this⟩

end Env

/-! ## The theorems -/

section Main
variable {Pf : List (Decl S)} {E : IEnv S}

mutual
/-- **The image of a value of type `τ` has type `⟦τ⟧`.** -/
theorem ty_value (hE : EnvOK E Pf) {Ω : TCtx S} : ∀ {v : Value S} {τ : Ty S}, VTy Pf v τ →
    HasTy Ω (vtm v) (tyImg E τ)
  | _, _, .atom hc => by subst hc; exact .const
  | _, _, .tuple hm hvs => by
    rw [hE.str hm]; simp only [vtm]; rw [vtmL_eq]
    have := ty_values (Ω := Ω) hE hvs; rw [List.map_map] at this; exact .tuple this
  | _, _, .tupleApp hm hl hvs => by
    rw [hE.app hm hl]; simp only [vtm]; rw [vtmL_eq]
    have := ty_values (Ω := Ω) hE hvs; rw [List.map_map, List.map_map] at this; exact .tuple this
theorem ty_values (hE : EnvOK E Pf) {Ω : TCtx S} : ∀ {vs : List (Value S)} {τs : List (Ty S)},
    VTys Pf vs τs → HasTyL Ω (vs.map vtm) (τs.map (tyImg E))
  | _, _, .nil => .nil
  | _, _, .cons h hs => .cons (ty_value hE h) (ty_values hE hs)
end

/-- **A declaration's image is well typed**, at the type of the declaration,
in the context of the types of the declarations before it; and the program's
let chain types a term as the context of all the declarations does. -/
theorem decls_typed (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    {tds : List (Tm S)} (hD : DTrs p.decls tds) :
    EnvOK (ienv p.decls) p.decls ∧
    (∀ (a : TVar) (U : FTy S), (a, U) ∈ gty (ienv p.decls) p.decls → ∀ α, ¬ U.Free α) ∧
    ∀ (t : Tm S) (T : FTy S), HasTy (gty (ienv p.decls) p.decls) t T → HasTy [] (letChain 0 tds t) T := by
  have hok := items_decls p.items [] had.1
  have hE := env_ok hok hU
  exact ⟨hE, ty_chain hE hU (wfin_of _ hok) hD (fun _ h => h) hok⟩

/-- **The image of an expression is well typed.**  An expression typed with
no constraint in the declarations of an admitted program, in a context `Γ`:
its image has the image of its type, in the context of the images of `Γ` and
the declarations' types. -/
theorem expr_typed (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} {t : Tm S} (h : Tr p.decls [] Γ e τ t) :
    HasTy (((Γ.map Prod.fst).map TVar.loc).zip (Γ.map (tyImg (ienv p.decls) ∘ Prod.snd)) ++
      gty (ienv p.decls) p.decls) t (tyImg (ienv p.decls) τ) := by
  have hok := items_decls p.items [] had.1
  have H : TyHyp p.decls (ienv p.decls) p.decls := ⟨env_ok hok hU, hU, wfin_of _ hok, fun _ h => h⟩
  have base : CtxOK p.decls (ienv p.decls) p.decls [] [] (gty (ienv p.decls) p.decls) :=
    ⟨(fun _ _ h => by cases h), (fun _ _ h => by cases h),
     (fun i d hi => by rw [gty_lookup, hi]; rfl), (fun _ _ h => by cases h)⟩
  have hC := (base.push Γ).mono (Γ₀ := Γ) (fun x τ hx => by rw [List.append_nil]; exact hx)
  exact ty_e H h hC

/-- **A closed expression's image, closed by the let chain, is well typed.** -/
theorem closed_expr_typed (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    {tds : List (Tm S)} (hD : DTrs p.decls tds) {e : Expr S} {τ : Ty S} {t : Tm S}
    (h : Tr p.decls [] [] e τ t) : HasTy [] (letChain 0 tds t) (tyImg (ienv p.decls) τ) :=
  (decls_typed p had hU hD).2.2 _ _ (by simpa using expr_typed p had hU h)

/-- A test's image, closed by the let chain of the declarations before it,
has type `bool`. -/
def TestTyped (pre : List (Decl S)) (tds : List (Tm S)) (t : Test S) : Prop :=
  ∀ tt, Tr pre [] [] t (.atom S.bool) tt → HasTy [] (letChain 0 tds tt) (.base S.bool)

theorem items_typed (Pf : List (Decl S)) (hok : DeclsOK [] Pf) (hU : Unique3 Pf) :
    ∀ (is : List (Item S)) (pre : List (Decl S)) (tds : List (Tm S)),
    DTrs pre tds → ItemsOK pre is → DeclsOK [] pre → (∀ d, d ∈ pre ++ Item.decls is → d ∈ Pf) →
    ItemsWith TestTyped pre tds is
  | [], _, _, _, _, _, _ => trivial
  | .decl d :: is, pre, tds, hD, hio, hpre, hs => by
    refine ⟨DTr.ex hio.1, fun td htd => ?_⟩
    exact items_typed Pf hok hU is (pre ++ [d]) (tds ++ [td]) (.snoc hD htd) hio.2
      (declsOK_append [] pre d hpre (by simpa using hio.1)) (by simpa [Item.decls] using hs)
  | .test t :: is, pre, tds, hD, hio, hpre, hs => by
    simp only [Item.decls] at hs
    have hsub : ∀ d, d ∈ pre → d ∈ Pf := fun d h => hs d (List.mem_append_left _ h)
    have hE := env_ok hok hU
    have H : TyHyp Pf (ienv Pf) pre := ⟨hE, hU, wfin_of _ hok, hsub⟩
    obtain ⟨_, hch⟩ := ty_chain hE hU (wfin_of _ hok) hD hsub hpre
    refine ⟨fun tt htr => hch _ _ (ty_e H htr ?_), items_typed Pf hok hU is pre tds hD hio.2 hpre hs⟩
    exact ⟨(fun _ _ h => by cases h), (fun _ _ h => by cases h),
      (fun i d hi => by rw [gty_lookup, hi]; rfl), (fun _ _ h => by cases h)⟩

/-- **The image of every test is well typed**, at `bool`, closed by the let
chain of the declarations before it. -/
theorem tests_typed (p : Program S) (had : p.admitted) (hU : Unique3 p.decls) :
    ItemsWith TestTyped [] [] p.items :=
  items_typed p.decls (items_decls p.items [] had.1) hU p.items [] [] .nil had.1 trivial
    (by simp [Program.decls])

end Main

namespace Listings

theorem listing1_typed : ItemsWith TestTyped [] [] listing1.items :=
  tests_typed listing1 listing1_admitted unique1

theorem listing2_typed : ItemsWith TestTyped [] [] listing2.items :=
  tests_typed listing2 listing2_admitted unique2

theorem listing3_typed : ItemsWith TestTyped [] [] listing3.items :=
  tests_typed listing3 listing3_admitted unique3

theorem listing4_typed : ItemsWith TestTyped [] [] listing4.items :=
  tests_typed listing4 listing4_admitted unique4

theorem pred_typed : ItemsWith TestTyped [] [] predProg.items :=
  tests_typed predProg pred_admitted uniqueP

theorem int_typed : ItemsWith TestTyped [] [] intProg.items :=
  tests_typed intProg int_admitted uniqueI

end Listings

end Jlt.Featherweight
