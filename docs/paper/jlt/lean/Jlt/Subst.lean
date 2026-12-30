import Jlt.Agreement

/-!
# The environment evaluator against evaluation by substitution

`Target`'s laws, and the model `MEv`, evaluate with environments and
closures (Landin's SECD machine; Kahn's natural semantics); System F is
defined by substitution (β-reduction).  This module ties the two, as
Plotkin, "Call-by-name, call-by-value and the λ-calculus", TCS 1 (1975),
Section 3, Theorem 1 (p. 131) does for the SECD machine: "For any program
`M`, `Eval_V(M) =α eval_V(M)`", where `eval_V` is defined recursively by
substitution.  Plotkin's proof reads a closure back as a term, `Real(⟨M, E⟩)
= [Real(E(x₁))/x₁]…[Real(E(xₙ))/xₙ] M`, and uses that extending the
environment commutes with substitution; here `real` and `subst_bind`.

What is proved here (`subst_eval_iff`, from `MEv.subst_sound` and
`EvS.subst_complete`), and how it differs from Plotkin's Theorem 1:

* Both sides are big-step relations: `MEv`, the model of `Target`, and
  `EvS`, a big-step `eval_V` by substitution.  Plotkin's `Eval_V` is the
  SECD machine's transition sequence; his `eval_V` is a recursive partial
  function.  `EvS` is shown deterministic (`EvS.det`), so it is a partial
  function too.
* The calculus is `Tm`: `λ` over several variables at once (β substitutes
  all arguments simultaneously, the first of two equal names binding, as
  `xs.zip ws ++ ρ'` does), `Λ` and its application with types erased,
  tuples and projections, the conditional on `S.tt`/`S.ff`, the operators
  with their δ-functions `S.unFn`, `S.binFn`, `S.pbinFn` (partial),
  `S.castFn`, and `iter`, unfolded `S.count c` times with the counter
  `S.index k`.  Plotkin has one-argument `λ` and constants with
  `Constapply`.
* Values are equal, not equal up to α: no renaming is done, as only closed
  terms are substituted.  This needs a hypothesis Plotkin has in his
  definition of closures: environments of well-formed values (`WfE`; a
  closure's body has no free variable but its parameters and those its
  environment binds) and terms whose free variables the environment binds
  (`Scoped`).  For a closed term in the empty environment both hold
  (`subst_eval_iff`).  The images that the translation produces satisfy
  them: a test's image closed by its let chain is a closed term
  (`test_closed`), and the environment of the definitions is well formed
  (`genv_wf`).
* Beyond Theorem 1: evaluation by substitution is reduction, in zero or
  more call-by-value steps, to a value (`EvS.reds`).

The corollaries compose with `Agreement`: `agreement_subst`,
`tests_agreement_subst`, `program_tests_true_subst`, `program_tests_reduce`.
-/

set_option autoImplicit false

namespace Jlt.Featherweight

variable {S : Atoms}

/-! ## Substitution -/

/-- A substitution: a term, or none, for each variable. -/
abbrev Sub (S : Atoms) := TVar → Option (Tm S)

/-- `σ` with the variables `xs` bound: none of them is replaced. -/
def hide (xs : List TVar) (σ : Sub S) : Sub S := fun a => if a ∈ xs then none else σ a

/-- The substitution of a list of pairs: the first pair of a name wins. -/
def look (l : List (TVar × Tm S)) : Sub S := fun a => l.lookup a

/-- `σ`, and where it has nothing, `τ`. -/
def ovr (σ τ : Sub S) : Sub S := fun a =>
  match σ a with
  | some u => some u
  | none => τ a

mutual
/-- Simultaneous substitution.  Under `λ x̄` the variables `x̄` are not
replaced.  No renaming is done: it is used for closed terms only, where
none is needed. -/
def subst (σ : Sub S) : Tm S → Tm S
  | .var a => (σ a).getD (.var a)
  | .const c => .const c
  | .lam xs b => .lam xs (subst (hide xs σ) b)
  | .app f as => .app (subst σ f) (substL σ as)
  | .tlam b => .tlam (subst σ b)
  | .tapp t => .tapp (subst σ t)
  | .tuple ts => .tuple (substL σ ts)
  | .proj k t => .proj k (subst σ t)
  | .ite c a b => .ite (subst σ c) (subst σ a) (subst σ b)
  | .un u t => .un u (subst σ t)
  | .bin o a b => .bin o (subst σ a) (subst σ b)
  | .pbin o a b => .pbin o (subst σ a) (subst σ b)
  | .cast b t => .cast b (subst σ t)
  | .iter n a f => .iter (subst σ n) (subst σ a) (subst σ f)
def substL (σ : Sub S) : List (Tm S) → List (Tm S)
  | [] => []
  | t :: ts => subst σ t :: substL σ ts
end

theorem substL_eq (σ : Sub S) : ∀ ts : List (Tm S), substL σ ts = ts.map (subst σ)
  | [] => rfl
  | t :: ts => by simp only [substL, List.map]; rw [substL_eq σ ts]

/-- `a` occurs free in a term. -/
inductive Free (a : TVar) : Tm S → Prop
  | var : Free a (.var a)
  | lam {xs : List TVar} {b : Tm S} : a ∉ xs → Free a b → Free a (.lam xs b)
  | app_f {f : Tm S} {as : List (Tm S)} : Free a f → Free a (.app f as)
  | app_a {f t : Tm S} {as : List (Tm S)} : t ∈ as → Free a t → Free a (.app f as)
  | tlam {b : Tm S} : Free a b → Free a (.tlam b)
  | tapp {t : Tm S} : Free a t → Free a (.tapp t)
  | tuple {t : Tm S} {ts : List (Tm S)} : t ∈ ts → Free a t → Free a (.tuple ts)
  | proj {k : Nat} {t : Tm S} : Free a t → Free a (.proj k t)
  | ite_c {c t u : Tm S} : Free a c → Free a (.ite c t u)
  | ite_t {c t u : Tm S} : Free a t → Free a (.ite c t u)
  | ite_e {c t u : Tm S} : Free a u → Free a (.ite c t u)
  | un {o : S.USym} {t : Tm S} : Free a t → Free a (.un o t)
  | bin_l {o : S.BSym} {t u : Tm S} : Free a t → Free a (.bin o t u)
  | bin_r {o : S.BSym} {t u : Tm S} : Free a u → Free a (.bin o t u)
  | pbin_l {o : S.PSym} {t u : Tm S} : Free a t → Free a (.pbin o t u)
  | pbin_r {o : S.PSym} {t u : Tm S} : Free a u → Free a (.pbin o t u)
  | cast {b : S.A} {t : Tm S} : Free a t → Free a (.cast b t)
  | iter_n {n t f : Tm S} : Free a n → Free a (.iter n t f)
  | iter_a {n t f : Tm S} : Free a t → Free a (.iter n t f)
  | iter_f {n t f : Tm S} : Free a f → Free a (.iter n t f)

/-- A closed term: no variable occurs free. -/
def Closed (t : Tm S) : Prop := ∀ a, ¬ Free a t

/-- A substitution of closed terms. -/
def CSub (σ : Sub S) : Prop := ∀ a u, σ a = some u → Closed u

theorem csub_hide {σ : Sub S} (h : CSub σ) (xs : List TVar) : CSub (hide xs σ) := by
  intro a u e
  unfold hide at e
  split at e
  · cases e
  · exact h a u e

mutual
/-- Substitution reads `σ` at the free variables only. -/
theorem subst_ext : ∀ (t : Tm S) {σ σ' : Sub S}, (∀ a, Free a t → σ a = σ' a) →
    subst σ t = subst σ' t
  | .var a, _, _, h => by simp only [subst]; rw [h a .var]
  | .const _, _, _, _ => rfl
  | .lam xs b, σ, σ', h => by
    simp only [subst]
    rw [subst_ext b (σ := hide xs σ) (σ' := hide xs σ') (fun a ha => by
      unfold hide
      split
      · rfl
      · exact h a (.lam ‹_› ha))]
  | .app f as, _, _, h => by
    simp only [subst]
    rw [subst_ext f (fun a ha => h a (.app_f ha)),
      substL_ext as (fun a t ht ha => h a (.app_a ht ha))]
  | .tlam b, _, _, h => by simp only [subst]; rw [subst_ext b (fun a ha => h a (.tlam ha))]
  | .tapp t, _, _, h => by simp only [subst]; rw [subst_ext t (fun a ha => h a (.tapp ha))]
  | .tuple ts, _, _, h => by
    simp only [subst]; rw [substL_ext ts (fun a t ht ha => h a (.tuple ht ha))]
  | .proj _ t, _, _, h => by simp only [subst]; rw [subst_ext t (fun a ha => h a (.proj ha))]
  | .ite c t u, _, _, h => by
    simp only [subst]
    rw [subst_ext c (fun a ha => h a (.ite_c ha)), subst_ext t (fun a ha => h a (.ite_t ha)),
      subst_ext u (fun a ha => h a (.ite_e ha))]
  | .un _ t, _, _, h => by simp only [subst]; rw [subst_ext t (fun a ha => h a (.un ha))]
  | .bin _ t u, _, _, h => by
    simp only [subst]
    rw [subst_ext t (fun a ha => h a (.bin_l ha)), subst_ext u (fun a ha => h a (.bin_r ha))]
  | .pbin _ t u, _, _, h => by
    simp only [subst]
    rw [subst_ext t (fun a ha => h a (.pbin_l ha)), subst_ext u (fun a ha => h a (.pbin_r ha))]
  | .cast _ t, _, _, h => by simp only [subst]; rw [subst_ext t (fun a ha => h a (.cast ha))]
  | .iter n t f, _, _, h => by
    simp only [subst]
    rw [subst_ext n (fun a ha => h a (.iter_n ha)), subst_ext t (fun a ha => h a (.iter_a ha)),
      subst_ext f (fun a ha => h a (.iter_f ha))]
theorem substL_ext : ∀ (ts : List (Tm S)) {σ σ' : Sub S},
    (∀ a, ∀ t ∈ ts, Free a t → σ a = σ' a) → substL σ ts = substL σ' ts
  | [], _, _, _ => rfl
  | t :: ts, _, _, h => by
    simp only [substL]
    rw [subst_ext t (fun a ha => h a t (List.mem_cons_self ..) ha),
      substL_ext ts (fun a t' ht ha => h a t' (List.mem_cons_of_mem _ ht) ha)]
end

theorem hide_none (xs : List TVar) : hide xs (fun _ => none : Sub S) = fun _ => none := by
  funext a; unfold hide; split <;> rfl

mutual
/-- The empty substitution is the identity. -/
theorem subst_none : ∀ t : Tm S, subst (fun _ => none) t = t
  | .var _ => rfl
  | .const _ => rfl
  | .lam xs b => by simp only [subst]; rw [hide_none, subst_none b]
  | .app f as => by simp only [subst]; rw [subst_none f, substL_none as]
  | .tlam b => by simp only [subst]; rw [subst_none b]
  | .tapp t => by simp only [subst]; rw [subst_none t]
  | .tuple ts => by simp only [subst]; rw [substL_none ts]
  | .proj _ t => by simp only [subst]; rw [subst_none t]
  | .ite c t u => by simp only [subst]; rw [subst_none c, subst_none t, subst_none u]
  | .un _ t => by simp only [subst]; rw [subst_none t]
  | .bin _ t u => by simp only [subst]; rw [subst_none t, subst_none u]
  | .pbin _ t u => by simp only [subst]; rw [subst_none t, subst_none u]
  | .cast _ t => by simp only [subst]; rw [subst_none t]
  | .iter n t f => by simp only [subst]; rw [subst_none n, subst_none t, subst_none f]
theorem substL_none : ∀ ts : List (Tm S), substL (fun _ => none) ts = ts
  | [] => rfl
  | t :: ts => by simp only [substL]; rw [subst_none t, substL_none ts]
end

/-- A closed term is left as it is. -/
theorem subst_closed {t : Tm S} (h : Closed t) (σ : Sub S) : subst σ t = t := by
  rw [subst_ext t (σ' := fun _ => none) (fun a ha => absurd ha (h a)), subst_none]

theorem hide_ovr (xs : List TVar) (σ τ : Sub S) :
    hide xs (ovr σ τ) = ovr (hide xs σ) (hide xs τ) := by
  funext a; unfold hide ovr; by_cases h : a ∈ xs <;> simp [h]

mutual
/-- **Two substitutions in turn**, the first of closed terms: one
substitution, the first where it has a term, else the second. -/
theorem subst_subst : ∀ (t : Tm S) {σ : Sub S} (τ : Sub S), CSub σ →
    subst τ (subst σ t) = subst (ovr σ τ) t
  | .var a, σ, τ, hσ => by
    simp only [subst, ovr]
    cases e : σ a with
    | some u => simp only [Option.getD_some]; exact subst_closed (hσ a u e) τ
    | none => simp only [Option.getD_none, subst]
  | .const _, _, _, _ => rfl
  | .lam xs b, σ, τ, hσ => by
    simp only [subst]; rw [subst_subst b _ (csub_hide hσ xs), hide_ovr]
  | .app f as, _, τ, hσ => by
    simp only [subst]; rw [subst_subst f τ hσ, substL_subst as τ hσ]
  | .tlam b, _, τ, hσ => by simp only [subst]; rw [subst_subst b τ hσ]
  | .tapp t, _, τ, hσ => by simp only [subst]; rw [subst_subst t τ hσ]
  | .tuple ts, _, τ, hσ => by simp only [subst]; rw [substL_subst ts τ hσ]
  | .proj _ t, _, τ, hσ => by simp only [subst]; rw [subst_subst t τ hσ]
  | .ite c t u, _, τ, hσ => by
    simp only [subst]; rw [subst_subst c τ hσ, subst_subst t τ hσ, subst_subst u τ hσ]
  | .un _ t, _, τ, hσ => by simp only [subst]; rw [subst_subst t τ hσ]
  | .bin _ t u, _, τ, hσ => by simp only [subst]; rw [subst_subst t τ hσ, subst_subst u τ hσ]
  | .pbin _ t u, _, τ, hσ => by simp only [subst]; rw [subst_subst t τ hσ, subst_subst u τ hσ]
  | .cast _ t, _, τ, hσ => by simp only [subst]; rw [subst_subst t τ hσ]
  | .iter n t f, _, τ, hσ => by
    simp only [subst]; rw [subst_subst n τ hσ, subst_subst t τ hσ, subst_subst f τ hσ]
theorem substL_subst : ∀ (ts : List (Tm S)) {σ : Sub S} (τ : Sub S), CSub σ →
    substL τ (substL σ ts) = substL (ovr σ τ) ts
  | [], _, _, _ => rfl
  | t :: ts, _, τ, hσ => by simp only [substL]; rw [subst_subst t τ hσ, substL_subst ts τ hσ]
end

mutual
/-- The free variables of `t[σ]`, `σ` of closed terms: those of `t` that
`σ` leaves. -/
theorem free_subst : ∀ (t : Tm S) {σ : Sub S} {a : TVar}, CSub σ → Free a (subst σ t) →
    Free a t ∧ σ a = none
  | .var c, σ, a, hσ, h => by
    simp only [subst] at h
    cases e : σ c with
    | some u => rw [e] at h; exact absurd h (hσ c u e a)
    | none => rw [e] at h; cases h; exact ⟨.var, e⟩
  | .const _, _, _, _, h => by cases h
  | .lam xs b, σ, a, hσ, h => by
    simp only [subst] at h
    cases h with
    | lam hn hb =>
      obtain ⟨h1, h2⟩ := free_subst b (csub_hide hσ xs) hb
      refine ⟨.lam hn h1, ?_⟩
      unfold hide at h2; simpa [hn] using h2
  | .app f as, _, _, hσ, h => by
    simp only [subst] at h
    cases h with
    | app_f h => obtain ⟨h1, h2⟩ := free_subst f hσ h; exact ⟨.app_f h1, h2⟩
    | app_a ht h =>
      obtain ⟨t, htm, h1, h2⟩ := freeL_subst as hσ ht h
      exact ⟨.app_a htm h1, h2⟩
  | .tlam b, _, _, hσ, h => by
    simp only [subst] at h
    cases h with | tlam h => obtain ⟨h1, h2⟩ := free_subst b hσ h; exact ⟨.tlam h1, h2⟩
  | .tapp t, _, _, hσ, h => by
    simp only [subst] at h
    cases h with | tapp h => obtain ⟨h1, h2⟩ := free_subst t hσ h; exact ⟨.tapp h1, h2⟩
  | .tuple ts, _, _, hσ, h => by
    simp only [subst] at h
    cases h with
    | tuple ht h =>
      obtain ⟨t, htm, h1, h2⟩ := freeL_subst ts hσ ht h
      exact ⟨.tuple htm h1, h2⟩
  | .proj _ t, _, _, hσ, h => by
    simp only [subst] at h
    cases h with | proj h => obtain ⟨h1, h2⟩ := free_subst t hσ h; exact ⟨.proj h1, h2⟩
  | .ite c t u, _, _, hσ, h => by
    simp only [subst] at h
    cases h with
    | ite_c h => obtain ⟨h1, h2⟩ := free_subst c hσ h; exact ⟨.ite_c h1, h2⟩
    | ite_t h => obtain ⟨h1, h2⟩ := free_subst t hσ h; exact ⟨.ite_t h1, h2⟩
    | ite_e h => obtain ⟨h1, h2⟩ := free_subst u hσ h; exact ⟨.ite_e h1, h2⟩
  | .un _ t, _, _, hσ, h => by
    simp only [subst] at h
    cases h with | un h => obtain ⟨h1, h2⟩ := free_subst t hσ h; exact ⟨.un h1, h2⟩
  | .bin _ t u, _, _, hσ, h => by
    simp only [subst] at h
    cases h with
    | bin_l h => obtain ⟨h1, h2⟩ := free_subst t hσ h; exact ⟨.bin_l h1, h2⟩
    | bin_r h => obtain ⟨h1, h2⟩ := free_subst u hσ h; exact ⟨.bin_r h1, h2⟩
  | .pbin _ t u, _, _, hσ, h => by
    simp only [subst] at h
    cases h with
    | pbin_l h => obtain ⟨h1, h2⟩ := free_subst t hσ h; exact ⟨.pbin_l h1, h2⟩
    | pbin_r h => obtain ⟨h1, h2⟩ := free_subst u hσ h; exact ⟨.pbin_r h1, h2⟩
  | .cast _ t, _, _, hσ, h => by
    simp only [subst] at h
    cases h with | cast h => obtain ⟨h1, h2⟩ := free_subst t hσ h; exact ⟨.cast h1, h2⟩
  | .iter n t f, _, _, hσ, h => by
    simp only [subst] at h
    cases h with
    | iter_n h => obtain ⟨h1, h2⟩ := free_subst n hσ h; exact ⟨.iter_n h1, h2⟩
    | iter_a h => obtain ⟨h1, h2⟩ := free_subst t hσ h; exact ⟨.iter_a h1, h2⟩
    | iter_f h => obtain ⟨h1, h2⟩ := free_subst f hσ h; exact ⟨.iter_f h1, h2⟩
theorem freeL_subst : ∀ (ts : List (Tm S)) {σ : Sub S} {a : TVar} {u : Tm S}, CSub σ →
    u ∈ substL σ ts → Free a u → ∃ t, t ∈ ts ∧ Free a t ∧ σ a = none
  | [], _, _, _, _, hm, _ => by cases hm
  | t :: ts, _, _, _, hσ, hm, h => by
    simp only [substL] at hm
    cases hm with
    | head => obtain ⟨h1, h2⟩ := free_subst t hσ h; exact ⟨t, List.mem_cons_self .., h1, h2⟩
    | tail _ hm =>
      obtain ⟨t', ht', h1, h2⟩ := freeL_subst ts hσ hm h
      exact ⟨t', List.mem_cons_of_mem _ ht', h1, h2⟩
end

/-! ## A value as the term it stands for

Plotkin's `Real`: a closure is its abstraction with its environment
substituted in. -/

mutual
def real : TVal S → Tm S
  | .const c => .const c
  | .tuple ws => .tuple (realL ws)
  | .clo ρ xs b => .lam xs (subst (hide xs (look (realE ρ))) b)
  | .tclo ρ b => .tlam (subst (look (realE ρ)) b)
def realL : List (TVal S) → List (Tm S)
  | [] => []
  | w :: ws => real w :: realL ws
def realE : TEnv S → List (TVar × Tm S)
  | [] => []
  | (a, w) :: ρ => (a, real w) :: realE ρ
end

theorem realL_eq : ∀ ws : List (TVal S), realL ws = ws.map real
  | [] => rfl
  | w :: ws => by simp only [realL, List.map]; rw [realL_eq ws]

theorem realE_eq : ∀ ρ : TEnv S, realE ρ = ρ.map fun p => (p.1, real p.2)
  | [] => rfl
  | (a, w) :: ρ => by simp only [realE, List.map]; rw [realE_eq ρ]

/-! ### Lookup -/

section Lookup
variable {β γ : Type}

theorem tl_append (l₁ l₂ : List (TVar × β)) (a : TVar) :
    (l₁ ++ l₂).lookup a = match l₁.lookup a with
      | some w => some w
      | none => l₂.lookup a := by
  induction l₁ with
  | nil => rfl
  | cons p l₁ ih =>
    obtain ⟨b, w⟩ := p
    by_cases e : a = b
    · subst e; simp only [List.cons_append, tlookup_cons_eq]
    · simp only [List.cons_append]; rw [tlookup_cons_ne _ _ e, tlookup_cons_ne _ _ e, ih]

theorem tl_map_snd (f : β → γ) (l : List (TVar × β)) (a : TVar) :
    (l.map fun p => (p.1, f p.2)).lookup a = (l.lookup a).map f := by
  induction l with
  | nil => rfl
  | cons p l ih =>
    obtain ⟨b, w⟩ := p
    by_cases e : a = b
    · subst e; simp only [List.map_cons, tlookup_cons_eq, Option.map_some]
    · simp only [List.map_cons]; rw [tlookup_cons_ne _ _ e, tlookup_cons_ne _ _ e, ih]

theorem zip_map_snd (f : β → γ) : ∀ (xs : List TVar) (ws : List β),
    xs.zip (ws.map f) = (xs.zip ws).map fun p => (p.1, f p.2)
  | [], _ => rfl
  | _ :: _, [] => rfl
  | x :: xs, w :: ws => by simp only [List.map_cons, List.zip_cons_cons]; rw [zip_map_snd f xs ws]

theorem tl_zip_some {a : TVar} : ∀ {xs : List TVar} {ws : List β}, xs.length = ws.length →
    a ∈ xs → ∃ w, (xs.zip ws).lookup a = some w
  | [], _, _, h => by cases h
  | _ :: _, [], hl, _ => by cases hl
  | x :: xs, w :: ws, hl, h => by
    simp only [List.zip_cons_cons]
    by_cases e : a = x
    · subst e; exact ⟨w, tlookup_cons_eq _ _ _⟩
    · rw [tlookup_cons_ne _ _ e]
      exact tl_zip_some (by simpa using hl) (by simpa [e] using h)

theorem tl_zip_none {a : TVar} : ∀ {xs : List TVar} (ws : List β), a ∉ xs →
    (xs.zip ws).lookup a = none
  | [], _, _ => rfl
  | _ :: _, [], _ => rfl
  | x :: xs, w :: ws, h => by
    simp only [List.zip_cons_cons]
    have e : a ≠ x := fun e => h (e ▸ List.mem_cons_self ..)
    rw [tlookup_cons_ne _ _ e]
    exact tl_zip_none ws (fun hm => h (List.mem_cons_of_mem _ hm))

theorem tl_mem {a : TVar} {w : β} : ∀ {l : List (TVar × β)}, l.lookup a = some w → (a, w) ∈ l
  | [], h => by cases h
  | (b, w') :: l, h => by
    by_cases e : a = b
    · subst e; rw [tlookup_cons_eq] at h; cases h; exact List.mem_cons_self ..
    · rw [tlookup_cons_ne _ _ e] at h; exact List.mem_cons_of_mem _ (tl_mem h)

theorem tl_of_mem {a : TVar} : ∀ {l : List (TVar × β)}, a ∈ l.map Prod.fst →
    ∃ w, l.lookup a = some w
  | [], h => by cases h
  | (b, w') :: l, h => by
    by_cases e : a = b
    · subst e; exact ⟨w', tlookup_cons_eq _ _ _⟩
    · rw [tlookup_cons_ne _ _ e]
      exact tl_of_mem (by simpa [e] using h)

theorem tl_none {a : TVar} : ∀ {l : List (TVar × β)}, a ∉ l.map Prod.fst →
    l.lookup a = none
  | [], _ => rfl
  | (b, w') :: l, h => by
    have e : a ≠ b := fun e => h (by simp [e])
    rw [tlookup_cons_ne _ _ e]
    exact tl_none (fun hm => h (List.mem_cons_of_mem _ hm))

end Lookup

/-- The substitution of an environment: each variable by the term its
value stands for. -/
def esub (ρ : TEnv S) : Sub S := fun a => (ρ.lookup a).map real

theorem look_realE (ρ : TEnv S) : look (realE ρ) = esub ρ := by
  funext a; unfold look esub; rw [realE_eq, tl_map_snd]

@[simp] theorem real_const (c : S.V) : real (.const c : TVal S) = .const c := rfl
@[simp] theorem real_tuple (ws : List (TVal S)) : real (.tuple ws) = .tuple (ws.map real) := by
  simp only [real]; rw [realL_eq]
@[simp] theorem real_clo (ρ : TEnv S) (xs : List TVar) (b : Tm S) :
    real (.clo ρ xs b) = .lam xs (subst (hide xs (esub ρ)) b) := by
  simp only [real]; rw [look_realE]
@[simp] theorem real_tclo (ρ : TEnv S) (b : Tm S) :
    real (.tclo ρ b) = .tlam (subst (esub ρ) b) := by
  simp only [real]; rw [look_realE]

theorem esub_nil : esub ([] : TEnv S) = fun _ => none := rfl

/-! ## Well-formed values

A closure whose body has no free variable but its parameters and those of
its environment, and an environment of such values.  These are the values
that stand for closed terms. -/

/-- A well-formed value. -/
inductive WfV : TVal S → Prop
  | const {c : S.V} : WfV (.const c)
  | tuple {ws : List (TVal S)} : (∀ w ∈ ws, WfV w) → WfV (.tuple ws)
  | clo {ρ : TEnv S} {xs : List TVar} {b : Tm S} : (∀ p ∈ ρ, WfV p.2) →
      (∀ a, Free a b → a ∈ xs ∨ a ∈ ρ.map Prod.fst) → WfV (.clo ρ xs b)
  | tclo {ρ : TEnv S} {b : Tm S} : (∀ p ∈ ρ, WfV p.2) →
      (∀ a, Free a b → a ∈ ρ.map Prod.fst) → WfV (.tclo ρ b)

/-- An environment of well-formed values. -/
def WfE (ρ : TEnv S) : Prop := ∀ p ∈ ρ, WfV p.2

/-- The free variables of `t` are bound in `ρ`. -/
def Scoped (ρ : TEnv S) (t : Tm S) : Prop := ∀ a, Free a t → a ∈ ρ.map Prod.fst

theorem csub_esub {ρ : TEnv S} (h : ∀ p ∈ ρ, Closed (real p.2)) : CSub (esub ρ) := by
  intro a u e
  unfold esub at e
  cases hl : ρ.lookup a with
  | none => rw [hl] at e; cases e
  | some w => rw [hl] at e; cases e; exact h (a, w) (tl_mem hl)

/-- **A well-formed value stands for a closed term.** -/
theorem WfV.closed {w : TVal S} (h : WfV w) : Closed (real w) := by
  induction h with
  | const => intro a ha; cases ha
  | tuple _ ih =>
    intro a ha
    rw [real_tuple] at ha
    cases ha with
    | tuple ht hf =>
      obtain ⟨w, hw, rfl⟩ := List.mem_map.1 ht
      exact ih w hw a hf
  | @clo ρ xs b _ hb ih =>
    intro a ha
    rw [real_clo] at ha
    cases ha with
    | lam hn hf =>
      obtain ⟨h1, h2⟩ := free_subst b (csub_hide (csub_esub ih) xs) hf
      unfold hide esub at h2
      simp only [hn, ite_false] at h2
      rcases hb a h1 with h3 | h3
      · exact hn h3
      · obtain ⟨w, hw⟩ := tl_of_mem h3
        rw [hw] at h2; cases h2
  | @tclo ρ b _ hb ih =>
    intro a ha
    rw [real_tclo] at ha
    cases ha with
    | tlam hf =>
      obtain ⟨h1, h2⟩ := free_subst b (csub_esub ih) hf
      unfold esub at h2
      obtain ⟨w, hw⟩ := tl_of_mem (hb a h1)
      rw [hw] at h2; cases h2

theorem WfE.closed {ρ : TEnv S} (h : WfE ρ) : ∀ p ∈ ρ, Closed (real p.2) :=
  fun p hp => (h p hp).closed

theorem WfE.csub {ρ : TEnv S} (h : WfE ρ) : CSub (esub ρ) := csub_esub h.closed

/-- **Plotkin's lemma**: binding `x̄` to `w̄` in front of an environment and
then substituting is substituting the environment under `λ x̄` and then the
terms of `w̄` for `x̄`. -/
theorem subst_bind {ρ : TEnv S} (hρ : WfE ρ) {xs : List TVar} {ws : List (TVal S)}
    (hl : xs.length = ws.length) (b : Tm S) :
    subst (look (xs.zip (realL ws))) (subst (hide xs (esub ρ)) b) =
      subst (esub (xs.zip ws ++ ρ)) b := by
  rw [subst_subst b _ (csub_hide hρ.csub xs)]
  congr 1
  funext a
  unfold ovr hide esub look
  by_cases ha : a ∈ xs
  · simp only [ha, ite_true]
    obtain ⟨w, hw⟩ := tl_zip_some hl ha
    rw [tl_append, hw, realL_eq, zip_map_snd, tl_map_snd, hw]
  · simp only [ha, ite_false]
    rw [tlookup_zip_notin xs ws ρ (fun x hx e => ha (by subst e; exact hx)),
      tl_zip_none _ ha]
    cases ρ.lookup a <;> rfl

theorem WfE.bind {ρ : TEnv S} (hρ : WfE ρ) {xs : List TVar} {ws : List (TVal S)}
    (hw : ∀ w ∈ ws, WfV w) : WfE (xs.zip ws ++ ρ) := by
  intro p hp
  rcases List.mem_append.1 hp with hp | hp
  · exact hw _ (List.of_mem_zip hp).2
  · exact hρ p hp

theorem dom_bind {ρ : TEnv S} {xs : List TVar} {ws : List (TVal S)} (hl : xs.length = ws.length)
    {a : TVar} (h : a ∈ xs ∨ a ∈ ρ.map Prod.fst) : a ∈ (xs.zip ws ++ ρ).map Prod.fst := by
  rw [List.map_append, List.map_fst_zip (by omega)]
  exact List.mem_append.2 h

/-! ## Evaluation by substitution

Plotkin's `eval_V`, big-step: the value of a closed term, with β done by
substitution.  The values are the constants, the abstractions and the
tuples of values. -/

mutual
/-- `EvS t u`: the closed term `t` has the value `u`, by substitution. -/
inductive EvS : Tm S → Tm S → Prop
  | const {c : S.V} : EvS (.const c) (.const c)
  | lam {xs : List TVar} {b : Tm S} : EvS (.lam xs b) (.lam xs b)
  | app {f b : Tm S} {as us : List (Tm S)} {xs : List TVar} {u : Tm S} :
      EvS f (.lam xs b) → EvSL as us → xs.length = us.length →
      EvS (subst (look (xs.zip us)) b) u → EvS (.app f as) u
  | tlam {b : Tm S} : EvS (.tlam b) (.tlam b)
  | tapp {t b u : Tm S} : EvS t (.tlam b) → EvS b u → EvS (.tapp t) u
  | tuple {ts us : List (Tm S)} : EvSL ts us → EvS (.tuple ts) (.tuple us)
  | proj {t : Tm S} {us : List (Tm S)} {k : Nat} {u : Tm S} :
      EvS t (.tuple us) → us[k]? = some u → EvS (.proj k t) u
  | if_true {c a b u : Tm S} : EvS c (.const S.tt) → EvS a u → EvS (.ite c a b) u
  | if_false {c a b u : Tm S} : EvS c (.const S.ff) → EvS b u → EvS (.ite c a b) u
  | un {o : S.USym} {t : Tm S} {c : S.V} : EvS t (.const c) →
      EvS (.un o t) (.const (S.unFn o c))
  | bin {o : S.BSym} {a b : Tm S} {c₁ c₂ : S.V} : EvS a (.const c₁) → EvS b (.const c₂) →
      EvS (.bin o a b) (.const (S.binFn o c₁ c₂))
  | pbin {o : S.PSym} {a b : Tm S} {c₁ c₂ c : S.V} : EvS a (.const c₁) → EvS b (.const c₂) →
      S.pbinFn o c₁ c₂ = some c → EvS (.pbin o a b) (.const c)
  | cast {b : S.A} {t : Tm S} {c : S.V} : EvS t (.const c) →
      EvS (.cast b t) (.const (S.castFn b c))
  | iter {tn ta tf b : Tm S} {c : S.V} {xs : List TVar} {us : Nat → Tm S} {u : Tm S} :
      EvS tn (.const c) → EvS ta (us 0) → EvS tf (.lam xs b) → xs.length = 2 →
      (∀ k, k < S.count c →
        EvS (subst (look (xs.zip [.const (S.index k), us k])) b) (us (k + 1))) →
      u = us (S.count c) → EvS (.iter tn ta tf) u
inductive EvSL : List (Tm S) → List (Tm S) → Prop
  | nil : EvSL [] []
  | cons {t u : Tm S} {ts us : List (Tm S)} : EvS t u → EvSL ts us → EvSL (t :: ts) (u :: us)
end

theorem EvSL.length : ∀ {ts us : List (Tm S)}, EvSL ts us → ts.length = us.length
  | _, _, .nil => rfl
  | _, _, .cons _ h => by simp [h.length]

mutual
/-- **Evaluation by substitution is deterministic.** -/
theorem EvS.det {t u u' : Tm S} (h : EvS t u) (h' : EvS t u') : u = u' :=
  match h with
  | .const => by cases h'; rfl
  | .lam => by cases h'; rfl
  | .app hf ha hl hb => by
    cases h' with
    | app hf' ha' hl' hb' =>
      have e := EvS.det hf hf'
      injection e with e1 e2; subst e1 e2
      have e := EvSL.det ha ha'; subst e
      exact EvS.det hb hb'
  | .tlam => by cases h'; rfl
  | .tapp ht hb => by
    cases h' with
    | tapp ht' hb' =>
      have e := EvS.det ht ht'
      injection e with e; subst e
      exact EvS.det hb hb'
  | .tuple hl => by
    cases h' with
    | tuple hl' => rw [EvSL.det hl hl']
  | .proj ht hk => by
    cases h' with
    | proj ht' hk' =>
      have e := EvS.det ht ht'
      injection e with e; subst e
      rw [hk] at hk'; exact Option.some.inj hk'
  | .if_true hc ha => by
    cases h' with
    | if_true _ ha' => exact EvS.det ha ha'
    | if_false hc' _ =>
      have e := EvS.det hc hc'; injection e with e; exact absurd e S.tt_ne_ff
  | .if_false hc hb => by
    cases h' with
    | if_true hc' _ =>
      have e := EvS.det hc hc'; injection e with e; exact absurd e.symm S.tt_ne_ff
    | if_false _ hb' => exact EvS.det hb hb'
  | .un ht => by
    cases h' with
    | un ht' => have e := EvS.det ht ht'; injection e with e; rw [e]
  | .bin ha hb => by
    cases h' with
    | bin ha' hb' =>
      have e1 := EvS.det ha ha'; have e2 := EvS.det hb hb'
      injection e1 with e1; injection e2 with e2; rw [e1, e2]
  | .pbin ha hb hp => by
    cases h' with
    | pbin ha' hb' hp' =>
      have e1 := EvS.det ha ha'; have e2 := EvS.det hb hb'
      injection e1 with e1; injection e2 with e2; subst e1 e2
      rw [hp] at hp'; injection hp' with e; rw [e]
  | .cast ht => by
    cases h' with
    | cast ht' => have e := EvS.det ht ht'; injection e with e; rw [e]
  | .iter (c := c) (us := us) hn ha hf hl hs hw => by
    cases h' with
    | iter hn' ha' hf' hl' hs' hw' =>
      rename_i us'
      subst hw hw'
      have e := EvS.det hn hn'; injection e with e; subst e
      have e := EvS.det hf hf'; injection e with e1 e2; subst e1 e2
      have key : ∀ k, k ≤ S.count c → us k = us' k := by
        intro k
        induction k with
        | zero => intro _; exact EvS.det ha ha'
        | succ k ih =>
          intro hk
          have e := ih (Nat.le_of_succ_le hk)
          have h2 := hs' k hk
          rw [← e] at h2
          exact EvS.det (hs k hk) h2
      exact key _ (Nat.le_refl _)
termination_by structural h
theorem EvSL.det {ts us us' : List (Tm S)} (h : EvSL ts us) (h' : EvSL ts us') : us = us' :=
  match h with
  | .nil => by cases h'; rfl
  | .cons h1 h2 => by
    cases h' with
    | cons h1' h2' => rw [EvS.det h1 h1', EvSL.det h2 h2']
termination_by structural h
end

mutual
/-- The term of a value is its own value. -/
theorem evS_real : ∀ w : TVal S, EvS (real w) (real w)
  | .const _ => .const
  | .tuple ws => by simp only [real]; exact .tuple (evSL_real ws)
  | .clo _ _ _ => by simp only [real]; exact .lam
  | .tclo _ _ => by simp only [real]; exact .tlam
theorem evSL_real : ∀ ws : List (TVal S), EvSL (realL ws) (realL ws)
  | [] => .nil
  | w :: ws => .cons (evS_real w) (evSL_real ws)
end

/-! ## Soundness: the environment evaluator, read back, evaluates by substitution -/

theorem wf_pair {k : Nat} {w : TVal S} (h : WfV w) :
    ∀ v ∈ [TVal.const (S.index k), w], WfV v := by
  intro v hv
  simp only [List.mem_cons, List.not_mem_nil, or_false] at hv
  rcases hv with rfl | rfl
  · exact .const
  · exact h

mutual
/-- The model's value of `t` in a well-formed environment, `t` scoped in it,
is well formed, and its term is the value by substitution of `t[ρ]`. -/
theorem MEv.subst_sound {ρ : TEnv S} {t : Tm S} {w : TVal S} (h : MEv ρ t w) :
    WfE ρ → Scoped ρ t → WfV w ∧ EvS (subst (esub ρ) t) (real w) :=
  match h with
  | .var hl => fun hρ _ => by
    refine ⟨hρ _ (tl_mem hl), ?_⟩
    simp only [subst, esub, hl, Option.map_some, Option.getD_some]
    exact evS_real _
  | .const => fun _ _ => ⟨.const, .const⟩
  | .lam (xs := xs) => fun hρ hs => by
    refine ⟨.clo hρ (fun a ha => ?_), ?_⟩
    · by_cases hx : a ∈ xs
      · exact .inl hx
      · exact .inr (hs a (.lam hx ha))
    · simp only [subst, real_clo]; exact .lam
  | .app (xs := xs) (ws := ws) hf ha hl hb => fun hρ hs => by
    obtain ⟨hwf, ef⟩ := MEv.subst_sound hf hρ (fun a h => hs a (.app_f h))
    obtain ⟨hwa, ea⟩ := MEvL.subst_sound ha hρ (fun a t ht h => hs a (.app_a ht h))
    cases hwf with
    | clo hρ' hb' =>
      obtain ⟨hw, eb⟩ := MEv.subst_sound hb (WfE.bind hρ' hwa) (fun a h => dom_bind hl (hb' a h))
      refine ⟨hw, ?_⟩
      simp only [subst]
      rw [real_clo] at ef
      refine .app ef ea (by rw [realL_eq, List.length_map]; exact hl) ?_
      rw [subst_bind hρ' hl]; exact eb
  | .tlam => fun hρ hs => ⟨.tclo hρ (fun a ha => hs a (.tlam ha)), by
      simp only [subst, real_tclo]; exact .tlam⟩
  | .tapp ht hb => fun hρ hs => by
    obtain ⟨hwt, et⟩ := MEv.subst_sound ht hρ (fun a h => hs a (.tapp h))
    cases hwt with
    | tclo hρ' hb' =>
      obtain ⟨hw, eb⟩ := MEv.subst_sound hb hρ' hb'
      refine ⟨hw, ?_⟩
      simp only [subst]
      rw [real_tclo] at et
      exact .tapp et eb
  | .tuple hl => fun hρ hs => by
    obtain ⟨hws, el⟩ := MEvL.subst_sound hl hρ (fun a t ht h => hs a (.tuple ht h))
    exact ⟨.tuple hws, by simp only [subst, real]; exact .tuple el⟩
  | .proj ht hk => fun hρ hs => by
    obtain ⟨hwt, et⟩ := MEv.subst_sound ht hρ (fun a h => hs a (.proj h))
    cases hwt with
    | tuple hws =>
      refine ⟨hws _ (List.mem_of_getElem? hk), ?_⟩
      simp only [subst]
      simp only [real] at et
      exact .proj et (by rw [realL_eq, List.getElem?_map, hk]; rfl)
  | .if_true hc ha => fun hρ hs => by
    obtain ⟨_, ec⟩ := MEv.subst_sound hc hρ (fun a h => hs a (.ite_c h))
    obtain ⟨hw, ea⟩ := MEv.subst_sound ha hρ (fun a h => hs a (.ite_t h))
    exact ⟨hw, .if_true ec ea⟩
  | .if_false hc hb => fun hρ hs => by
    obtain ⟨_, ec⟩ := MEv.subst_sound hc hρ (fun a h => hs a (.ite_c h))
    obtain ⟨hw, eb⟩ := MEv.subst_sound hb hρ (fun a h => hs a (.ite_e h))
    exact ⟨hw, .if_false ec eb⟩
  | .un ht => fun hρ hs => by
    obtain ⟨_, et⟩ := MEv.subst_sound ht hρ (fun a h => hs a (.un h))
    exact ⟨.const, .un et⟩
  | .bin ha hb => fun hρ hs => by
    obtain ⟨_, ea⟩ := MEv.subst_sound ha hρ (fun a h => hs a (.bin_l h))
    obtain ⟨_, eb⟩ := MEv.subst_sound hb hρ (fun a h => hs a (.bin_r h))
    exact ⟨.const, .bin ea eb⟩
  | .pbin ha hb hp => fun hρ hs => by
    obtain ⟨_, ea⟩ := MEv.subst_sound ha hρ (fun a h => hs a (.pbin_l h))
    obtain ⟨_, eb⟩ := MEv.subst_sound hb hρ (fun a h => hs a (.pbin_r h))
    exact ⟨.const, .pbin ea eb hp⟩
  | .cast ht => fun hρ hs => by
    obtain ⟨_, et⟩ := MEv.subst_sound ht hρ (fun a h => hs a (.cast h))
    exact ⟨.const, .cast et⟩
  | .iter (ρ' := ρ') (b := b) (c := c) (xs := xs) (ws := ws) hn ha hf hl hs' hw => fun hρ hs => by
    obtain ⟨_, en⟩ := MEv.subst_sound hn hρ (fun a h => hs a (.iter_n h))
    obtain ⟨hw0, ea⟩ := MEv.subst_sound ha hρ (fun a h => hs a (.iter_a h))
    obtain ⟨hwf, ef⟩ := MEv.subst_sound hf hρ (fun a h => hs a (.iter_f h))
    cases hwf with
    | clo hρ' hb' =>
      have hl2 : ∀ k, xs.length = [TVal.const (S.index k), ws k].length := by simp [hl]
      have hwk : ∀ k, k ≤ S.count c → WfV (ws k) := by
        intro k
        induction k with
        | zero => intro _; exact hw0
        | succ k ih =>
          intro hk
          exact (MEv.subst_sound (hs' k hk) (WfE.bind hρ' (wf_pair (ih (by omega))))
            (fun a h => dom_bind (hl2 k) (hb' a h))).1
      have hstep : ∀ k, k < S.count c →
          EvS (subst (look (xs.zip [.const (S.index k), real (ws k)])) (subst (hide xs (esub ρ')) b))
            (real (ws (k + 1))) := by
        intro k hk
        have h2 := (MEv.subst_sound (hs' k hk) (WfE.bind hρ' (wf_pair (hwk k (by omega))))
            (fun a h => dom_bind (hl2 k) (hb' a h))).2
        have e := subst_bind hρ' (hl2 k) b
        simp only [realL, real_const] at e
        rw [e]; exact h2
      subst hw
      refine ⟨hwk _ (Nat.le_refl _), ?_⟩
      simp only [subst]
      rw [real_clo] at ef
      exact .iter (us := fun k => real (ws k)) en ea ef hl hstep rfl
termination_by structural h
theorem MEvL.subst_sound {ρ : TEnv S} {ts : List (Tm S)} {ws : List (TVal S)} (h : MEvL ρ ts ws) :
    WfE ρ → (∀ a, ∀ t ∈ ts, Free a t → a ∈ ρ.map Prod.fst) →
      (∀ w ∈ ws, WfV w) ∧ EvSL (substL (esub ρ) ts) (realL ws) :=
  match h with
  | .nil => fun _ _ => ⟨fun _ h => (by cases h), .nil⟩
  | .cons h1 h2 => fun hρ hs => by
    obtain ⟨a1, b1⟩ := MEv.subst_sound h1 hρ (fun a h => hs a _ (List.mem_cons_self ..) h)
    obtain ⟨a2, b2⟩ := MEvL.subst_sound h2 hρ
      (fun a t ht h => hs a t (List.mem_cons_of_mem _ ht) h)
    refine ⟨fun w hw => ?_, .cons b1 b2⟩
    cases hw with
    | head => exact a1
    | tail _ hw => exact a2 _ hw
termination_by structural h
end

/-! ## Completeness: a value by substitution is read back from the environment evaluator -/

theorem real_eq_const {w : TVal S} {c : S.V} (h : real w = .const c) : w = .const c := by
  cases w with
  | const c' => simp only [real_const] at h; cases h; rfl
  | tuple _ => simp at h
  | clo _ _ _ => simp at h
  | tclo _ _ => simp at h

theorem real_eq_lam {w : TVal S} {xs : List TVar} {b : Tm S} (h : real w = .lam xs b) :
    ∃ ρ' b', w = .clo ρ' xs b' ∧ subst (hide xs (esub ρ')) b' = b := by
  cases w with
  | clo ρ' xs' b' =>
    simp only [real_clo] at h
    injection h with e1 e2; subst e1; exact ⟨_, _, rfl, e2⟩
  | const _ => simp at h
  | tuple _ => simp at h
  | tclo _ _ => simp at h

theorem real_eq_tlam {w : TVal S} {b : Tm S} (h : real w = .tlam b) :
    ∃ ρ' b', w = .tclo ρ' b' ∧ subst (esub ρ') b' = b := by
  cases w with
  | tclo ρ' b' => simp only [real_tclo] at h; injection h with e; exact ⟨_, _, rfl, e⟩
  | const _ => simp at h
  | tuple _ => simp at h
  | clo _ _ _ => simp at h

theorem real_eq_tuple {w : TVal S} {us : List (Tm S)} (h : real w = .tuple us) :
    ∃ ws, w = .tuple ws ∧ realL ws = us := by
  cases w with
  | tuple ws => simp only [real] at h; injection h with e; exact ⟨_, rfl, e⟩
  | const _ => simp at h
  | clo _ _ _ => simp at h
  | tclo _ _ => simp at h

theorem realL_get {ws : List (TVal S)} {us : List (Tm S)} (e : realL ws = us) {k : Nat}
    {u : Tm S} (h : us[k]? = some u) : ∃ w, ws[k]? = some w ∧ real w = u := by
  subst e
  rw [realL_eq, List.getElem?_map] at h
  cases hk : ws[k]? with
  | none => rw [hk] at h; cases h
  | some w => rw [hk] at h; cases h; exact ⟨w, rfl, rfl⟩

theorem var_case {ρ : TEnv S} {a : TVar} {t₀ u : Tm S} (hρ : WfE ρ) (hs : Scoped ρ (.var a))
    (e : subst (esub ρ) (.var a) = t₀) (h : EvS t₀ u) :
    ∃ w, MEv ρ (.var a) w ∧ WfV w ∧ real w = u := by
  obtain ⟨w, hw⟩ := tl_of_mem (hs a .var)
  simp only [subst, esub, hw, Option.map_some, Option.getD_some] at e
  subst e
  exact ⟨w, .var hw, hρ _ (tl_mem hw), (EvS.det h (evS_real w)).symm⟩

mutual
/-- A value by substitution of `t[ρ]`, `ρ` well formed and `t` scoped in
it, is the term of a well-formed value the model gives `t` in `ρ`. -/
theorem EvS.subst_complete {t₀ u : Tm S} (h : EvS t₀ u) : ∀ (ρ : TEnv S) (t : Tm S), WfE ρ →
    Scoped ρ t → subst (esub ρ) t = t₀ → ∃ w, MEv ρ t w ∧ WfV w ∧ real w = u :=
  match h with
  | .const => fun ρ t hρ hs e => by
    cases t
    case var a => exact var_case hρ hs e .const
    case const c => simp only [subst] at e; cases e; exact ⟨_, .const, .const, rfl⟩
    all_goals simp [subst] at e
  | .lam => fun ρ t hρ hs e => by
    cases t
    case var a => exact var_case hρ hs e .lam
    case lam xs b =>
      simp only [subst] at e
      injection e with e1 e2
      subst e1 e2
      refine ⟨_, .lam, .clo hρ (fun a ha => ?_), by rw [real_clo]⟩
      by_cases hx : a ∈ xs
      · exact .inl hx
      · exact .inr (hs a (.lam hx ha))
    all_goals simp [subst] at e
  | .app (xs := xs) hf ha hl hb => fun ρ t hρ hs e => by
    cases t
    case var a => exact var_case hρ hs e (.app hf ha hl hb)
    case app f as =>
      simp only [subst] at e
      injection e with e1 e2
      obtain ⟨wf, hmf, hwf, ewf⟩ := EvS.subst_complete hf _ _ hρ (fun a h => hs a (.app_f h)) e1
      obtain ⟨ws, hma, hwa, ewa⟩ := EvSL.subst_complete ha _ _ hρ
        (fun a t ht h => hs a (.app_a ht h)) e2
      obtain ⟨ρ', b', rfl, eb⟩ := real_eq_lam ewf
      cases hwf with
      | clo hρ' hb' =>
        have hl' : xs.length = ws.length := by rw [hl, ← ewa, realL_eq, List.length_map]
        obtain ⟨w, hmb, hw, ew⟩ := EvS.subst_complete hb _ _ (WfE.bind hρ' hwa)
          (fun a h => dom_bind hl' (hb' a h)) (by rw [← subst_bind hρ' hl', ewa, eb])
        exact ⟨w, .app hmf hma hl' hmb, hw, ew⟩
    all_goals simp [subst] at e
  | .tlam => fun ρ t hρ hs e => by
    cases t
    case var a => exact var_case hρ hs e .tlam
    case tlam b =>
      simp only [subst] at e
      injection e with e1
      subst e1
      exact ⟨_, .tlam, .tclo hρ (fun a ha => hs a (.tlam ha)), by rw [real_tclo]⟩
    all_goals simp [subst] at e
  | .tapp ht hb => fun ρ t hρ hs e => by
    cases t
    case var a => exact var_case hρ hs e (.tapp ht hb)
    case tapp t =>
      simp only [subst] at e
      injection e with e1
      obtain ⟨wt, hmt, hwt, ewt⟩ := EvS.subst_complete ht _ _ hρ (fun a h => hs a (.tapp h)) e1
      obtain ⟨ρ', b', rfl, eb⟩ := real_eq_tlam ewt
      cases hwt with
      | tclo hρ' hb' =>
        obtain ⟨w, hmb, hw, ew⟩ := EvS.subst_complete hb _ _ hρ' hb' eb
        exact ⟨w, .tapp hmt hmb, hw, ew⟩
    all_goals simp [subst] at e
  | .tuple hl => fun ρ t hρ hs e => by
    cases t
    case var a => exact var_case hρ hs e (.tuple hl)
    case tuple ts =>
      simp only [subst] at e
      injection e with e1
      obtain ⟨ws, hm, hw, ew⟩ := EvSL.subst_complete hl _ _ hρ (fun a t ht h => hs a (.tuple ht h)) e1
      exact ⟨_, .tuple hm, .tuple hw, by simp only [real]; rw [ew]⟩
    all_goals simp [subst] at e
  | .proj ht hk => fun ρ t hρ hs e => by
    cases t
    case var a => exact var_case hρ hs e (.proj ht hk)
    case proj k t =>
      simp only [subst] at e
      injection e with e1 e2
      subst e1
      obtain ⟨wt, hmt, hwt, ewt⟩ := EvS.subst_complete ht _ _ hρ (fun a h => hs a (.proj h)) e2
      obtain ⟨ws, rfl, ews⟩ := real_eq_tuple ewt
      obtain ⟨w, hk', ew⟩ := realL_get ews hk
      cases hwt with
      | tuple hws => exact ⟨w, .proj hmt hk', hws w (List.mem_of_getElem? hk'), ew⟩
    all_goals simp [subst] at e
  | .if_true hc ha => fun ρ t hρ hs e => by
    cases t
    case var a => exact var_case hρ hs e (.if_true hc ha)
    case ite t₀ t₁ t₂ =>
      simp only [subst] at e
      injection e with e1 e2 e3
      obtain ⟨wc, hmc, _, ewc⟩ := EvS.subst_complete hc _ _ hρ (fun a h => hs a (.ite_c h)) e1
      have := real_eq_const ewc; subst this
      obtain ⟨w, hma, hw, ew⟩ := EvS.subst_complete ha _ _ hρ (fun a h => hs a (.ite_t h)) e2
      exact ⟨w, .if_true hmc hma, hw, ew⟩
    all_goals simp [subst] at e
  | .if_false hc hb => fun ρ t hρ hs e => by
    cases t
    case var a => exact var_case hρ hs e (.if_false hc hb)
    case ite t₀ t₁ t₂ =>
      simp only [subst] at e
      injection e with e1 e2 e3
      obtain ⟨wc, hmc, _, ewc⟩ := EvS.subst_complete hc _ _ hρ (fun a h => hs a (.ite_c h)) e1
      have := real_eq_const ewc; subst this
      obtain ⟨w, hmb, hw, ew⟩ := EvS.subst_complete hb _ _ hρ (fun a h => hs a (.ite_e h)) e3
      exact ⟨w, .if_false hmc hmb, hw, ew⟩
    all_goals simp [subst] at e
  | .un ht => fun ρ t hρ hs e => by
    cases t
    case var a => exact var_case hρ hs e (.un ht)
    case un o t =>
      simp only [subst] at e
      injection e with e1 e2
      subst e1
      obtain ⟨wt, hmt, _, ewt⟩ := EvS.subst_complete ht _ _ hρ (fun a h => hs a (.un h)) e2
      have := real_eq_const ewt; subst this
      exact ⟨_, .un hmt, .const, rfl⟩
    all_goals simp [subst] at e
  | .bin ha hb => fun ρ t hρ hs e => by
    cases t
    case var a => exact var_case hρ hs e (.bin ha hb)
    case bin o t₁ t₂ =>
      simp only [subst] at e
      injection e with e1 e2 e3
      subst e1
      obtain ⟨w1, hm1, _, ew1⟩ := EvS.subst_complete ha _ _ hρ (fun a h => hs a (.bin_l h)) e2
      obtain ⟨w2, hm2, _, ew2⟩ := EvS.subst_complete hb _ _ hρ (fun a h => hs a (.bin_r h)) e3
      have := real_eq_const ew1; subst this
      have := real_eq_const ew2; subst this
      exact ⟨_, .bin hm1 hm2, .const, rfl⟩
    all_goals simp [subst] at e
  | .pbin ha hb hp => fun ρ t hρ hs e => by
    cases t
    case var a => exact var_case hρ hs e (.pbin ha hb hp)
    case pbin o t₁ t₂ =>
      simp only [subst] at e
      injection e with e1 e2 e3
      subst e1
      obtain ⟨w1, hm1, _, ew1⟩ := EvS.subst_complete ha _ _ hρ (fun a h => hs a (.pbin_l h)) e2
      obtain ⟨w2, hm2, _, ew2⟩ := EvS.subst_complete hb _ _ hρ (fun a h => hs a (.pbin_r h)) e3
      have := real_eq_const ew1; subst this
      have := real_eq_const ew2; subst this
      exact ⟨_, .pbin hm1 hm2 hp, .const, rfl⟩
    all_goals simp [subst] at e
  | .cast ht => fun ρ t hρ hs e => by
    cases t
    case var a => exact var_case hρ hs e (.cast ht)
    case cast b t =>
      simp only [subst] at e
      injection e with e1 e2
      subst e1
      obtain ⟨wt, hmt, _, ewt⟩ := EvS.subst_complete ht _ _ hρ (fun a h => hs a (.cast h)) e2
      have := real_eq_const ewt; subst this
      exact ⟨_, .cast hmt, .const, rfl⟩
    all_goals simp [subst] at e
  | .iter (c := c) (xs := xs) (us := us) hn ha hf hl hs' hu => fun ρ t hρ hs e => by
    cases t
    case var a => exact var_case hρ hs e (.iter hn ha hf hl hs' hu)
    case iter tn ta tf =>
      simp only [subst] at e
      injection e with e1 e2 e3
      obtain ⟨wn, hmn, _, ewn⟩ := EvS.subst_complete hn _ _ hρ (fun a h => hs a (.iter_n h)) e1
      have := real_eq_const ewn; subst this
      obtain ⟨w0, hm0, hw0, ew0⟩ := EvS.subst_complete ha _ _ hρ (fun a h => hs a (.iter_a h)) e2
      obtain ⟨wf, hmf, hwf, ewf⟩ := EvS.subst_complete hf _ _ hρ (fun a h => hs a (.iter_f h)) e3
      obtain ⟨ρ', b', rfl, eb⟩ := real_eq_lam ewf
      cases hwf with
      | clo hρ' hb' =>
        have build : ∀ n, n ≤ S.count c → ∃ ws : Nat → TVal S, ws 0 = w0 ∧
            (∀ k, k ≤ n → WfV (ws k) ∧ real (ws k) = us k) ∧
            ∀ k, k < n → MEv (xs.zip [.const (S.index k), ws k] ++ ρ') b' (ws (k + 1)) := by
          intro n
          induction n with
          | zero =>
            intro _
            refine ⟨fun _ => w0, rfl, fun k hk => ?_, fun k hk => absurd hk (Nat.not_lt_zero _)⟩
            obtain rfl : k = 0 := by omega
            exact ⟨hw0, ew0⟩
          | succ n ih =>
            intro hn'
            obtain ⟨ws, h0, hw, hm⟩ := ih (by omega)
            obtain ⟨hwn, ewn⟩ := hw n (Nat.le_refl _)
            have hl2 : xs.length = [TVal.const (S.index n), ws n].length := by simp [hl]
            obtain ⟨w', hm', hw'', ew'⟩ := EvS.subst_complete (hs' n (by omega)) _ _
              (WfE.bind hρ' (wf_pair hwn)) (fun a h => dom_bind hl2 (hb' a h))
              (by rw [← subst_bind hρ' hl2, eb]; simp only [realL, real_const, ewn])
            refine ⟨fun j => if j = n + 1 then w' else ws j, by simp [h0], ?_, ?_⟩
            · intro k hk
              by_cases hkn : k = n + 1
              · subst hkn; simp only [ite_true]; exact ⟨hw'', ew'⟩
              · simp only [hkn, ite_false]; exact hw k (by omega)
            · intro k hk
              have hk1 : k ≠ n + 1 := by omega
              by_cases hkn : k = n
              · subst hkn; simp only [hk1, ite_true, ite_false]; exact hm'
              · have hk2 : k + 1 ≠ n + 1 := by omega
                simp only [hk1, hk2, ite_false]; exact hm k (by omega)
        obtain ⟨ws, h0, hw, hm⟩ := build _ (Nat.le_refl _)
        obtain ⟨hwc, ewc⟩ := hw _ (Nat.le_refl _)
        subst hu
        exact ⟨ws (S.count c), .iter hmn (by rw [h0]; exact hm0) hmf hl hm rfl, hwc, ewc⟩
    all_goals simp [subst] at e
termination_by structural h
theorem EvSL.subst_complete {ts₀ us : List (Tm S)} (h : EvSL ts₀ us) :
    ∀ (ρ : TEnv S) (ts : List (Tm S)), WfE ρ → (∀ a, ∀ t ∈ ts, Free a t → a ∈ ρ.map Prod.fst) →
      substL (esub ρ) ts = ts₀ → ∃ ws, MEvL ρ ts ws ∧ (∀ w ∈ ws, WfV w) ∧ realL ws = us :=
  match h with
  | .nil => fun ρ ts _ _ e => by
    cases ts with
    | nil => exact ⟨[], .nil, fun _ h => (by cases h), rfl⟩
    | cons t ts => simp [substL] at e
  | .cons h1 h2 => fun ρ ts hρ hs e => by
    cases ts with
    | nil => simp [substL] at e
    | cons t ts =>
      simp only [substL] at e
      injection e with e1 e2
      obtain ⟨w, hm, hw, ew⟩ := EvS.subst_complete h1 _ _ hρ
        (fun a h => hs a t (List.mem_cons_self ..) h) e1
      obtain ⟨ws, hms, hws, ews⟩ := EvSL.subst_complete h2 _ _ hρ
        (fun a t' ht h => hs a t' (List.mem_cons_of_mem _ ht) h) e2
      refine ⟨w :: ws, .cons hm hms, fun w' hw' => ?_, by simp only [realL]; rw [ew, ews]⟩
      cases hw' with
      | head => exact hw
      | tail _ h => exact hws _ h
termination_by structural h
end

/-! ## Plotkin's Theorem 1 -/

/-- **Soundness** (Plotkin's `Eval_V(M) = eval_V(M)`, one direction, in an
environment): a value of the model, read back as a term, is the value by
substitution of the term with the environment substituted in. -/
theorem plotkin_sound {ρ : TEnv S} {t : Tm S} {w : TVal S} (h : (model S).ev ρ t w)
    (hρ : WfE ρ) (hs : Scoped ρ t) : EvS (subst (esub ρ) t) (real w) :=
  (MEv.subst_sound h hρ hs).2

/-- **Completeness**, the other direction: a value by substitution is the
term of a value of the model. -/
theorem plotkin_complete {ρ : TEnv S} {t u : Tm S} (h : EvS (subst (esub ρ) t) u)
    (hρ : WfE ρ) (hs : Scoped ρ t) : ∃ w, (model S).ev ρ t w ∧ real w = u := by
  obtain ⟨w, hm, _, e⟩ := EvS.subst_complete h ρ t hρ hs rfl
  exact ⟨w, hm, e⟩

theorem wfE_nil : WfE ([] : TEnv S) := fun _ h => by cases h

theorem subst_esub_nil (t : Tm S) : subst (esub []) t = t := by rw [esub_nil, subst_none]

/-- **Plotkin 1975, Theorem 1, here.**  A closed term has value `u` by
substitution exactly when the environment evaluator (the model) gives it a
value whose term is `u`. -/
theorem subst_eval_iff {t u : Tm S} (h : Closed t) :
    EvS t u ↔ ∃ w, (model S).ev [] t w ∧ real w = u := by
  constructor
  · intro he
    obtain ⟨w, hm, _, e⟩ := EvS.subst_complete he [] t wfE_nil (fun a ha => absurd ha (h a))
      (subst_esub_nil t)
    exact ⟨w, hm, e⟩
  · rintro ⟨w, hm, rfl⟩
    have := (MEv.subst_sound hm wfE_nil (fun a ha => absurd ha (h a))).2
    rwa [subst_esub_nil] at this

/-! ## The images of the translation are scoped

The free variables of an image are variables of its context, definitions
before it, and records of the constraints in scope; the images of the
declarations are closed but for the definitions before them; so a test's
image, closed by the let chain, is a closed term. -/

section Scope
variable {P : List (Decl S)} {DR : List (Constr S × TVar)}

/-- The variables an image may have free: one of the context, the place of
one of the `n` definitions, or the record of a constraint in scope. -/
def InScope (n : Nat) (DR : List (Constr S × TVar)) (Γ : Ctx S) (a : TVar) : Prop :=
  (∃ x, a = .loc x ∧ x ∈ Γ.map Prod.fst) ∨ (∃ i, a = .glob i ∧ i < n) ∨ ∃ Q, (Q, a) ∈ DR

theorem InScope.nil {n : Nat} {Γ : Ctx S} {a : TVar} (h : InScope n DR [] a) :
    InScope n DR Γ a := by
  rcases h with ⟨_, _, hx⟩ | h | h
  · cases hx
  · exact .inr (.inl h)
  · exact .inr (.inr h)

theorem InScope.pop {n : Nat} {Γ : Ctx S} {x : Name} {σ : Ty S} {a : TVar}
    (h : InScope n DR ((x, σ) :: Γ) a) (hn : a ≠ .loc x) : InScope n DR Γ a := by
  rcases h with ⟨y, rfl, hy⟩ | h | h
  · simp only [List.map_cons, List.mem_cons] at hy
    rcases hy with rfl | hy
    · exact absurd rfl hn
    · exact .inl ⟨y, rfl, hy⟩
  · exact .inr (.inl h)
  · exact .inr (.inr h)

theorem lt_of_getElem? {α : Type} {l : List α} {i : Nat} {x : α} (h : l[i]? = some x) :
    i < l.length := (List.getElem?_eq_some_iff.1 h).1

theorem name_mem_of_lookup {β : Type} {x : Name} : ∀ {l : List (Name × β)} {b : β},
    l.lookup x = some b → x ∈ l.map Prod.fst
  | [], _, h => by cases h
  | (y, c) :: l, _, h => by
    rw [lookup_cons] at h
    by_cases e : x = y
    · subst e; exact List.mem_cons_self ..
    · simp only [e, ↓reduceIte] at h; exact List.mem_cons_of_mem _ (name_mem_of_lookup h)

theorem name_lookup_of_mem {β : Type} {x : Name} : ∀ {l : List (Name × β)},
    x ∈ l.map Prod.fst → ∃ b, l.lookup x = some b
  | [], h => by cases h
  | (y, c) :: l, h => by
    rw [lookup_cons]
    by_cases e : x = y
    · simp only [e, ↓reduceIte]; exact ⟨c, rfl⟩
    · simp only [e, ↓reduceIte]
      simp only [List.map_cons, List.mem_cons, e, false_or] at h
      exact name_lookup_of_mem h

theorem convTm_free {τ : Ty S} {t : Tm S} {a : TVar} (h : Free a (convTm τ t)) : Free a t := by
  cases τ <;> simp only [convTm] at h <;> first | exact h | (cases h; assumption)

theorem projs_free {n : Nat} {t u : Tm S} {a : TVar} (hu : u ∈ projs n t) (h : Free a u) :
    Free a t := by
  obtain ⟨k, _, rfl⟩ := List.mem_map.1 hu
  cases h; assumption

theorem loc_mem_locs {ps : List (Param S)} {x : Name} (h : x ∈ (ctx ps).map Prod.fst) :
    TVar.loc x ∈ locs ps := by
  simp only [ctx, List.map_map] at h
  simp only [locs]
  exact List.mem_map_of_mem h

theorem loc_mem_locs_flocs {ps : List (Param S)} {fs : List (Ty S × Name)} {x : Name}
    (h : x ∈ (ctx ps ++ fieldCtx fs).map Prod.fst) : TVar.loc x ∈ locs ps ++ flocs fs := by
  simp only [ctx, fieldCtx, List.map_append, List.map_map] at h
  simp only [locs, flocs, ← List.map_append]
  exact List.mem_map_of_mem (by simpa using h)

theorem NTr.free : ∀ {Q : Constr S} {t : Tm S}, NTr P DR Q t → ∀ a, Free a t → ∃ Q, (Q, a) ∈ DR
  | _, _, .here h, _, hf => by cases hf; exact ⟨_, h⟩
  | _, _, .unfold hN _ _ _, a, hf => by cases hf with | proj hf => exact NTr.free hN a hf

theorem glob_in {n i : Nat} {Γ : Ctx S} (h : i < n) : InScope n DR Γ (.glob i) :=
  .inr (.inl ⟨i, rfl, h⟩)

mutual
theorem Tr.free {Γ : Ctx S} {e : Expr S} {τ : Ty S} {t : Tm S} (h : Tr P DR Γ e τ t) :
    ∀ a, Free a t → InScope P.length DR Γ a :=
  match h with
  | .var hl => fun _ hf => by cases hf; exact .inl ⟨_, rfl, name_mem_of_lookup hl⟩
  | .const _ => fun _ hf => by cases hf
  | .un _ he => fun a hf => by cases hf with | un hf => exact Tr.free he a hf
  | .bin _ h₁ h₂ => fun a hf => by
    cases hf with
    | bin_l hf => exact Tr.free h₁ a hf
    | bin_r hf => exact Tr.free h₂ a hf
  | .pbin _ h₁ h₂ => fun a hf => by
    cases hf with
    | pbin_l hf => exact Tr.free h₁ a hf
    | pbin_r hf => exact Tr.free h₂ a hf
  | .cond h₀ h₁ h₂ => fun a hf => by
    cases hf with
    | ite_c hf => exact Tr.free h₀ a hf
    | ite_t hf => exact Tr.free h₁ a hf
    | ite_e hf => exact Tr.free h₂ a hf
  | .cast he _ => fun a hf => Tr.free he a (convTm_free hf)
  | .call hi _ ha => fun a hf => by
    cases hf with
    | app_f hf => cases hf; exact glob_in (lt_of_getElem? hi)
    | app_a ht hf => exact TrArgs.free ha a _ ht hf
  | .use hi _ hQ _ ha _ => fun a hf => by
    cases hf with
    | app_f hf =>
      cases hf with
      | app_f hf => cases hf with | tapp hf => cases hf; exact glob_in (lt_of_getElem? hi)
      | app_a ht hf => exact (TrEntAll.free hQ a _ ht hf).nil
    | app_a ht hf => exact TrArgs.free ha a _ ht hf
  | .req hN _ ha _ => fun a hf => by
    cases hf with
    | app_f hf => cases hf with | proj hf => exact .inr (.inr (NTr.free hN a hf))
    | app_a ht hf => exact TrArgs.free ha a _ ht hf
  | .conv hN _ ha _ => fun a hf => by
    cases hf with
    | app_f hf => cases hf with | proj hf => exact .inr (.inr (NTr.free hN a hf))
    | app_a ht hf => exact TrArgs.free ha a _ ht hf
  | .ocall he hi ha => fun a hf => by
    cases hf with
    | app_f hf => cases hf; exact glob_in (lt_of_getElem? hi)
    | app_a ht hf =>
      rcases List.mem_append.1 ht with ht | ht
      · exact TrArgs.free ha a _ ht hf
      · exact Tr.free he a (projs_free ht hf)
  | .ouse he hi _ hQ ha _ => fun a hf => by
    cases hf with
    | app_f hf =>
      cases hf with
      | app_f hf => cases hf with | tapp hf => cases hf; exact glob_in (lt_of_getElem? hi)
      | app_a ht hf => exact (TrEntAll.free hQ a _ ht hf).nil
    | app_a ht hf =>
      rcases List.mem_append.1 ht with ht | ht
      · exact TrArgs.free ha a _ ht hf
      · exact Tr.free he a (projs_free ht hf)
  | .agg _ ha => fun a hf => by cases hf with | tuple ht hf => exact TrArgs.free ha a _ ht hf
  | .aggUse _ _ _ ha => fun a hf => by
    cases hf with | tuple ht hf => exact TrArgs.free ha a _ ht hf
  | .mem he _ _ _ => fun a hf => by cases hf with | proj hf => exact Tr.free he a hf
  | .memUse he _ _ _ _ _ => fun a hf => by cases hf with | proj hf => exact Tr.free he a hf
  | .cid _ _ => fun _ hf => by cases hf
termination_by structural h

theorem TrArgs.free {Γ : Ctx S} {es : List (Expr S)} {τs : List (Ty S)} {ts : List (Tm S)}
    (h : TrArgs P DR Γ es τs ts) : ∀ a, ∀ t ∈ ts, Free a t → InScope P.length DR Γ a :=
  match h with
  | .nil => fun _ _ ht _ => by cases ht
  | .cons he hs => fun a t ht hf => by
    cases ht with
    | head => exact Tr.free he a hf
    | tail _ ht => exact TrArgs.free hs a t ht hf
termination_by structural h

theorem TrEnt.free {Q : Constr S} {t : Tm S} (h : TrEnt P DR Q t) :
    ∀ a, Free a t → InScope P.length DR [] a :=
  match h with
  | .named hN => fun a hf => .inr (.inr (NTr.free hN a hf))
  | .concept _ _ hQ => fun a hf => by
    cases hf with | tuple ht hf => exact TrEntAll.free hQ a _ ht hf
  | .req hr => fun a hf => by
    cases hf with
    | tuple ht hf =>
      obtain ⟨F, hF, rfl⟩ := List.mem_map.1 ht
      cases hf with
      | lam hn hf =>
        rcases TrReqs.free hr a F hF hf with ⟨x, rfl, hx⟩ | h | h
        · exact absurd (loc_mem_locs hx) hn
        · exact .inr (.inl h)
        · exact .inr (.inr h)
termination_by structural h

theorem TrEntAll.free {Qs : List (Constr S)} {ts : List (Tm S)} (h : TrEntAll P DR Qs ts) :
    ∀ a, ∀ t ∈ ts, Free a t → InScope P.length DR [] a :=
  match h with
  | .nil => fun _ _ ht _ => by cases ht
  | .cons he hs => fun a t ht hf => by
    cases ht with
    | head => exact TrEnt.free he a hf
    | tail _ ht => exact TrEntAll.free hs a t ht hf
termination_by structural h

theorem TrReqs.free {Γ : Ctx S} {rs : List (Req S)} {Fs : List (Tm S)} (h : TrReqs P DR Γ rs Fs) :
    ∀ a, ∀ F ∈ Fs, Free a F → InScope P.length DR Γ a :=
  match h with
  | .nil => fun _ _ ht _ => by cases ht
  | .cons hr hs => fun a F ht hf => by
    cases ht with
    | head => exact Tr.free hr a hf
    | tail _ ht => exact TrReqs.free hs a F ht hf
  | .conv hr _ hs => fun a F ht hf => by
    cases ht with
    | head => exact Tr.free hr a (convTm_free hf)
    | tail _ ht => exact TrReqs.free hs a F ht hf
termination_by structural h
end

theorem TrStep.free {Γ : Ctx S} {x : Name} {s : Step S} {τ : Ty S} {t : Tm S}
    (h : TrStep P DR Γ x s τ t) : ∀ a, Free a t → InScope P.length DR Γ a := by
  cases h with
  | assign he => exact Tr.free he
  | ite h₀ h₁ h₂ =>
    intro a hf
    cases hf with
    | ite_c hf => exact Tr.free h₀ a hf
    | ite_t hf => exact Tr.free h₁ a hf
    | ite_e hf => exact Tr.free h₂ a hf

theorem TrBody.free {Γ : Ctx S} {B : Body S} {τ : Ty S} {t : Tm S} (h : TrBody P DR Γ B τ t) :
    ∀ a, Free a t → InScope P.length DR Γ a := by
  induction h with
  | decl he _ ih =>
    intro a hf
    cases hf with
    | app_f hf =>
      cases hf with
      | lam hn hf => exact (ih a hf).pop (fun e => hn (by simp [e]))
    | app_a ht hf =>
      simp only [List.mem_cons, List.not_mem_nil, or_false] at ht
      subst ht
      exact Tr.free he a hf
  | ret he => exact Tr.free he
  | branch h₀ h₁ h₂ =>
    intro a hf
    cases hf with
    | ite_c hf => exact Tr.free h₀ a hf
    | ite_t hf => exact Tr.free h₁ a hf
    | ite_e hf => exact Tr.free h₂ a hf
  | loop hn hx hs =>
    intro a hf
    cases hf with
    | iter_n hf => cases hf; exact .inl ⟨_, rfl, name_mem_of_lookup hn⟩
    | iter_a hf => cases hf; exact .inl ⟨_, rfl, name_mem_of_lookup hx⟩
    | iter_f hf =>
      cases hf with
      | lam hn' hf => exact (TrStep.free hs a hf).pop (fun e => hn' (by simp [e]))

/-- **The image of a declaration has no free variable but the places of the
definitions before it.** -/
theorem DTr.free {d : Decl S} {td : Tm S} (h : DTr P d td) :
    ∀ a, Free a td → ∃ i, a = .glob i ∧ i < P.length := by
  intro a hf
  cases h with
  | fn hB =>
    cases hf with
    | lam hn hf =>
      rcases TrBody.free hB a hf with ⟨x, rfl, hx⟩ | h | ⟨_, h⟩
      · exact absurd (loc_mem_locs hx) hn
      · exact h
      · cases h
  | tmpl hB =>
    cases hf with
    | tlam hf =>
      cases hf with
      | lam hq hf =>
        cases hf with
        | lam hn hf =>
          rcases TrBody.free hB a hf with ⟨x, rfl, hx⟩ | h | ⟨_, h⟩
          · exact absurd (loc_mem_locs hx) hn
          · exact h
          · exact absurd (List.of_mem_zip h).2 hq
  | strct hB =>
    cases hf with
    | lam hn hf =>
      rcases TrBody.free hB a hf with ⟨x, rfl, hx⟩ | h | ⟨_, h⟩
      · exact absurd (loc_mem_locs_flocs hx) hn
      · exact h
      · cases h
  | strctT hB =>
    cases hf with
    | tlam hf =>
      cases hf with
      | lam hq hf =>
        cases hf with
        | lam hn hf =>
          rcases TrBody.free hB a hf with ⟨x, rfl, hx⟩ | h | ⟨_, h⟩
          · exact absurd (loc_mem_locs_flocs hx) hn
          · exact h
          · exact absurd (List.of_mem_zip h).2 hq
  | concept => cases hf with | tuple ht _ => cases ht
  | struct0 => cases hf with | tuple ht _ => cases ht

/-- Each image of a declaration has no free variable but the places before
its own. -/
theorem DTrs.free : ∀ {P : List (Decl S)} {tds : List (Tm S)}, DTrs P tds →
    ∀ j td, tds[j]? = some td → ∀ a, Free a td → ∃ i, a = .glob i ∧ i < j
  | _, _, .nil, _, _, h, _, _ => by cases h
  | _, _, .snoc (tds := tds) hs hd, j, td', h, a, hf => by
    by_cases hj : j < tds.length
    · rw [List.getElem?_append_left hj] at h
      exact DTrs.free hs j td' h a hf
    · rw [List.getElem?_append_right (by omega)] at h
      have hj' : j - tds.length = 0 := by
        cases hk : j - tds.length with
        | zero => rfl
        | succ _ => rw [hk] at h; simp at h
      rw [hj'] at h
      simp only [List.getElem?_cons_zero, Option.some.injEq] at h
      subst h
      obtain ⟨i, e, hi⟩ := DTr.free hd a hf
      exact ⟨i, e, by rw [← DTrs.length hs] at hi; omega⟩

theorem letChain_free : ∀ (tds : List (Tm S)) (k : Nat) (t : Tm S),
    (∀ j td, tds[j]? = some td → ∀ a, Free a td → ∃ i, a = .glob i ∧ i < k + j) →
    (∀ a, Free a t → ∃ i, a = .glob i ∧ i < k + tds.length) →
    ∀ a, Free a (letChain k tds t) → ∃ i, a = .glob i ∧ i < k
  | [], k, t, _, ht, a, hf => by simpa using ht a hf
  | td :: tds, k, t, hd, ht, a, hf => by
    simp only [letChain] at hf
    cases hf with
    | app_f hf =>
      cases hf with
      | lam hn hf =>
        obtain ⟨i, rfl, hi⟩ := letChain_free tds (k + 1) t
          (fun j td' h a hf => by
            obtain ⟨i, e, hi⟩ := hd (j + 1) td' (by simpa using h) a hf
            exact ⟨i, e, by omega⟩)
          (fun a hf => by
            obtain ⟨i, e, hi⟩ := ht a hf
            exact ⟨i, e, by simp only [List.length_cons] at hi; omega⟩) _ hf
        have : i ≠ k := fun e => hn (by simp [e])
        exact ⟨i, rfl, by omega⟩
    | app_a hm hf =>
      simp only [List.mem_cons, List.not_mem_nil, or_false] at hm
      subst hm
      obtain ⟨i, e, hi⟩ := hd 0 _ rfl a hf
      exact ⟨i, e, by omega⟩

/-- **A test's image, closed by the let chain of the declarations before it,
is a closed term.** -/
theorem test_closed {pre : List (Decl S)} {tds : List (Tm S)} (hD : DTrs pre tds) {t : Test S}
    {tt : Tm S} (htr : Tr pre [] [] t (.atom S.bool) tt) : Closed (letChain 0 tds tt) := by
  intro a hf
  obtain ⟨i, _, hi⟩ := letChain_free tds 0 tt
    (fun j td h a hf => by simpa using DTrs.free hD j td h a hf)
    (fun a hf => by
      rcases Tr.free htr a hf with ⟨_, _, hx⟩ | ⟨i, e, hi⟩ | ⟨_, h⟩
      · cases hx
      · exact ⟨i, e, by rw [DTrs.length hD]; omega⟩
      · cases h) a hf
  omega

end Scope

/-! ## Agreement, by substitution -/

mutual
theorem wfv_vimg : ∀ v : Value S, WfV (vimg v)
  | .atom _ => .const
  | .tuple vs => by simp only [vimg]; exact .tuple (wfvL_vimg vs)
theorem wfvL_vimg : ∀ vs : List (Value S), ∀ w ∈ vimgL vs, WfV w
  | [], _, h => by cases h
  | v :: vs, w, h => by
    simp only [vimgL] at h
    cases h with
    | head => exact wfv_vimg v
    | tail _ h => exact wfvL_vimg vs w h
end

mutual
/-- The term of the image of a value of FJlt is the value written as a term. -/
theorem real_vimg : ∀ v : Value S, real (vimg v) = vtm v
  | .atom _ => rfl
  | .tuple vs => by simp only [vimg, vtm, real]; rw [realL_vimgL vs]
theorem realL_vimgL : ∀ vs : List (Value S), realL (vimgL vs) = vtmL vs
  | [] => rfl
  | v :: vs => by simp only [vimgL, vtmL, realL]; rw [real_vimg v, realL_vimgL vs]
end

theorem wfE_envImg (η : Env S) : WfE (envImg η) := by
  intro p hp
  obtain ⟨xv, _, rfl⟩ := List.mem_map.1 hp
  exact wfv_vimg _

theorem gval_wf {G : TEnv S} {td : Tm S} (hG : WfE G) (hs : Scoped G td) : WfV (gval G td) := by
  cases td
  case lam xs b =>
    refine .clo hG (fun a h => ?_)
    by_cases hx : a ∈ xs
    · exact .inl hx
    · exact .inr (hs a (.lam hx h))
  case tlam b => exact .tclo hG (fun a h => hs a (.tlam h))
  all_goals exact .tuple (fun _ h => by cases h)

theorem genvAux_wf : ∀ (tds : List (Tm S)) (k : Nat) (G : TEnv S), WfE G →
    (∀ i, i < k → TVar.glob i ∈ G.map Prod.fst) →
    (∀ j td, tds[j]? = some td → ∀ a, Free a td → ∃ i, a = .glob i ∧ i < k + j) →
    WfE (genvAux k G tds) ∧ ∀ i, i < k + tds.length → TVar.glob i ∈ (genvAux k G tds).map Prod.fst
  | [], k, G, hG, hdom, _ => ⟨hG, fun i hi => hdom i (by simpa using hi)⟩
  | td :: tds, k, G, hG, hdom, hd => by
    simp only [genvAux]
    have hs : Scoped G td := by
      intro a hf
      obtain ⟨i, rfl, hi⟩ := hd 0 td rfl a hf
      exact hdom i (by omega)
    have hG' : WfE ((TVar.glob k, gval G td) :: G) := by
      intro p hp
      cases hp with
      | head => exact gval_wf hG hs
      | tail _ hp => exact hG p hp
    have hdom' : ∀ i, i < k + 1 → TVar.glob i ∈ ((TVar.glob k, gval G td) :: G).map Prod.fst := by
      intro i hi
      by_cases e : i = k
      · subst e; exact List.mem_cons_self ..
      · exact List.mem_cons_of_mem _ (hdom i (by omega))
    obtain ⟨h1, h2⟩ := genvAux_wf tds (k + 1) _ hG' hdom' (fun j td' h a hf => by
      obtain ⟨i, e, hi⟩ := hd (j + 1) td' (by simpa using h) a hf
      exact ⟨i, e, by omega⟩)
    exact ⟨h1, fun i hi => h2 i (by simp only [List.length_cons] at hi; omega)⟩

/-- The environment of a program's definitions is well formed, and binds the
place of each. -/
theorem genv_wf {P : List (Decl S)} {tds : List (Tm S)} (hD : DTrs P tds) :
    WfE (genv tds) ∧ ∀ i, i < tds.length → TVar.glob i ∈ (genv tds).map Prod.fst := by
  have := genvAux_wf tds 0 [] wfE_nil (fun _ h => absurd h (Nat.not_lt_zero _))
    (fun j td h a hf => by simpa using DTrs.free hD j td h a hf)
  simpa [genv] using this

/-- **Agreement by substitution, for an expression.**  Under the hypotheses
of `agreement`: the image of the expression, with the images of the values
of its variables and the definitions of the program substituted in,
evaluates by substitution to the value of the expression written as a term,
and to nothing else. -/
theorem agreement_subst (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    (hC : Coherent p.decls) {tds : List (Tm S)} (hD : DTrs p.decls tds)
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} {t : Tm S} (h : Tr p.decls [] Γ e τ t)
    {η : Env S} (hA : Agree p.decls η Γ) (hg : e.Guarded []) {v : Value S}
    (hv : Eval p.decls η e v) :
    ∀ u, EvS (subst (esub (envImg η ++ genv tds)) t) u ↔ u = vtm v := by
  have hm := agreement (model S) p had hU hC hD h hA hg hv
  obtain ⟨hGw, hGd⟩ := genv_wf hD
  have hρ : WfE (envImg η ++ genv tds) := by
    intro q hq
    rcases List.mem_append.1 hq with hq | hq
    · exact wfE_envImg η q hq
    · exact hGw q hq
  have hs : Scoped (envImg η ++ genv tds) t := by
    intro a hf
    rw [List.map_append]
    rcases Tr.free h a hf with ⟨x, rfl, hx⟩ | ⟨i, rfl, hi⟩ | ⟨_, h⟩
    · obtain ⟨σ, hσ⟩ := name_lookup_of_mem hx
      obtain ⟨w, hw, _⟩ := hA x σ hσ
      have := envImg_loc (genv tds) η x w hw
      rw [← List.map_append]
      exact List.mem_map_of_mem (f := Prod.fst) (tl_mem this)
    · exact List.mem_append_right _ (hGd i (by rw [DTrs.length hD]; exact hi))
    · cases h
  have he := (MEv.subst_sound hm hρ hs).2
  rw [real_vimg] at he
  exact fun u => ⟨fun hu => EvS.det hu he, fun e => e ▸ he⟩

/-- `ItemsWith` carries a property from one predicate to another, given the
images of the declarations before each test. -/
theorem ItemsWith.mono_dtrs {Pr Pr' : List (Decl S) → List (Tm S) → Test S → Prop}
    (h : ∀ pre tds t, DTrs pre tds → Pr pre tds t → Pr' pre tds t) :
    ∀ (is : List (Item S)) (pre : List (Decl S)) (tds : List (Tm S)), DTrs pre tds →
      ItemsWith Pr pre tds is → ItemsWith Pr' pre tds is
  | [], _, _, _, _ => trivial
  | .decl _ :: is, _, _, hD, hw =>
    ⟨hw.1, fun td htd => ItemsWith.mono_dtrs h is _ _ (.snoc hD htd) (hw.2 td htd)⟩
  | .test _ :: is, _, _, hD, hw => ⟨h _ _ _ hD hw.1, ItemsWith.mono_dtrs h is _ _ hD hw.2⟩

/-- A test agrees by substitution: it has an image; and at each value `c`
it has, every image, closed by the let chain of the declarations before it,
is a closed term that evaluates by substitution to `c` and to nothing else. -/
def TestAgreesSubst (pre : List (Decl S)) (tds : List (Tm S)) (t : Test S) : Prop :=
  (∃ tt, Tr pre [] [] t (.atom S.bool) tt) ∧
  ∀ c, Eval pre [] t (.atom c) → ∀ tt, Tr pre [] [] t (.atom S.bool) tt →
    Closed (letChain 0 tds tt) ∧ ∀ u, EvS (letChain 0 tds tt) u ↔ u = .const c

/-- **Agreement for the tests, by substitution.**  In an admitted program
with clause 2b, every test agrees by substitution (`TestAgreesSubst`). -/
theorem tests_agreement_subst (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    (hC : Coherent p.decls) : ItemsWith TestAgreesSubst [] [] p.items := by
  refine ItemsWith.mono_dtrs ?_ _ _ _ .nil (tests_agreement (model S) p had hU hC)
  intro pre tds t hD hA
  refine ⟨hA.1, fun c hv tt htr => ?_⟩
  have hcl := test_closed hD htr
  have he := ((subst_eval_iff hcl).2 ⟨_, (hA.2 c hv tt htr).2, rfl⟩ : EvS _ (real (.const c)))
  exact ⟨hcl, fun u => ⟨fun hu => EvS.det hu he, fun e => e ▸ he⟩⟩

/-- **Corollary**: in an admitted program with clause 2b whose tests hold,
the image of every test, closed by its let chain, evaluates by substitution
to `true` and to nothing else. -/
theorem program_tests_true_subst (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    (hC : Coherent p.decls) (hh : p.holds) :
    ItemsWith (fun pre tds t => ∀ tt, Tr pre [] [] t (.atom S.bool) tt →
      ∀ u, EvS (letChain 0 tds tt) u ↔ u = .const S.tt) [] [] p.items := by
  refine ItemsWith.mono_dtrs ?_ _ _ _ .nil (program_tests_true (model S) p had hU hC hh)
  intro pre tds t hD hT tt htr
  have hcl := test_closed hD htr
  have he := ((subst_eval_iff hcl).2 ⟨_, (hT tt htr).2, rfl⟩ : EvS _ (real (.const S.tt)))
  exact fun u => ⟨fun hu => EvS.det hu he, fun e => e ▸ he⟩

/-! ## One-step reduction

Call-by-value reduction, left to right: β at values for `λ x̄` (all the
arguments at once), β for `Λ`, projection, the conditional, δ for the
operators, and the unfolding of `iter` into `count c` applications. -/

/-- The values of evaluation by substitution. -/
inductive TmVal : Tm S → Prop
  | const {c : S.V} : TmVal (.const c)
  | lam {xs : List TVar} {b : Tm S} : TmVal (.lam xs b)
  | tlam {b : Tm S} : TmVal (.tlam b)
  | tuple {us : List (Tm S)} : (∀ u ∈ us, TmVal u) → TmVal (.tuple us)

/-- `iter` unfolded from the counter `k`, `n` times, on `a`:
`f (k+n-1) (… (f k a))`. -/
def itTerm (f : Tm S) : Nat → Nat → Tm S → Tm S
  | _, 0, a => a
  | k, n + 1, a => itTerm f (k + 1) n (.app f [.const (S.index k), a])

mutual
/-- One step of call-by-value reduction. -/
inductive Red : Tm S → Tm S → Prop
  | app_f {f f' : Tm S} {as : List (Tm S)} : Red f f' → Red (.app f as) (.app f' as)
  | app_a {f : Tm S} {as as' : List (Tm S)} : TmVal f → RedL as as' → Red (.app f as) (.app f as')
  | beta {xs : List TVar} {b : Tm S} {us : List (Tm S)} : (∀ u ∈ us, TmVal u) →
      xs.length = us.length → Red (.app (.lam xs b) us) (subst (look (xs.zip us)) b)
  | tapp_t {t t' : Tm S} : Red t t' → Red (.tapp t) (.tapp t')
  | tbeta {b : Tm S} : Red (.tapp (.tlam b)) b
  | tuple {ts ts' : List (Tm S)} : RedL ts ts' → Red (.tuple ts) (.tuple ts')
  | proj_t {k : Nat} {t t' : Tm S} : Red t t' → Red (.proj k t) (.proj k t')
  | proj {k : Nat} {us : List (Tm S)} {u : Tm S} : (∀ u ∈ us, TmVal u) → us[k]? = some u →
      Red (.proj k (.tuple us)) u
  | ite_c {c c' a b : Tm S} : Red c c' → Red (.ite c a b) (.ite c' a b)
  | ite_t {a b : Tm S} : Red (.ite (.const S.tt) a b) a
  | ite_f {a b : Tm S} : Red (.ite (.const S.ff) a b) b
  | un_t {o : S.USym} {t t' : Tm S} : Red t t' → Red (.un o t) (.un o t')
  | un {o : S.USym} {c : S.V} : Red (.un o (.const c)) (.const (S.unFn o c))
  | bin_l {o : S.BSym} {a a' b : Tm S} : Red a a' → Red (.bin o a b) (.bin o a' b)
  | bin_r {o : S.BSym} {a b b' : Tm S} : TmVal a → Red b b' → Red (.bin o a b) (.bin o a b')
  | bin {o : S.BSym} {c₁ c₂ : S.V} :
      Red (.bin o (.const c₁) (.const c₂)) (.const (S.binFn o c₁ c₂))
  | pbin_l {o : S.PSym} {a a' b : Tm S} : Red a a' → Red (.pbin o a b) (.pbin o a' b)
  | pbin_r {o : S.PSym} {a b b' : Tm S} : TmVal a → Red b b' → Red (.pbin o a b) (.pbin o a b')
  | pbin {o : S.PSym} {c₁ c₂ c : S.V} : S.pbinFn o c₁ c₂ = some c →
      Red (.pbin o (.const c₁) (.const c₂)) (.const c)
  | cast_t {b : S.A} {t t' : Tm S} : Red t t' → Red (.cast b t) (.cast b t')
  | cast {b : S.A} {c : S.V} : Red (.cast b (.const c)) (.const (S.castFn b c))
  | iter_n {n n' a f : Tm S} : Red n n' → Red (.iter n a f) (.iter n' a f)
  | iter_a {n a a' f : Tm S} : TmVal n → Red a a' → Red (.iter n a f) (.iter n a' f)
  | iter_f {n a f f' : Tm S} : TmVal n → TmVal a → Red f f' → Red (.iter n a f) (.iter n a f')
  | iter {c : S.V} {a : Tm S} {xs : List TVar} {b : Tm S} : TmVal a →
      Red (.iter (.const c) a (.lam xs b)) (itTerm (.lam xs b) 0 (S.count c) a)
/-- One step in a list: the first term that is not a value. -/
inductive RedL : List (Tm S) → List (Tm S) → Prop
  | head {t t' : Tm S} {ts : List (Tm S)} : Red t t' → RedL (t :: ts) (t' :: ts)
  | tail {v : Tm S} {ts ts' : List (Tm S)} : TmVal v → RedL ts ts' → RedL (v :: ts) (v :: ts')
end

/-- Zero or more steps. -/
inductive Star {α : Type} (r : α → α → Prop) : α → α → Prop
  | refl {a : α} : Star r a a
  | step {a b c : α} : r a b → Star r b c → Star r a c

theorem Star.trans {α : Type} {r : α → α → Prop} {a b c : α} (h : Star r a b) (h' : Star r b c) :
    Star r a c := by
  induction h with
  | refl => exact h'
  | step h1 _ ih => exact .step h1 (ih h')

theorem Star.single {α : Type} {r : α → α → Prop} {a b : α} (h : r a b) : Star r a b :=
  .step h .refl

theorem Star.lift {α β : Type} {r : α → α → Prop} {r' : β → β → Prop} (f : α → β)
    (hf : ∀ a b, r a b → r' (f a) (f b)) {a b : α} (h : Star r a b) : Star r' (f a) (f b) := by
  induction h with
  | refl => exact .refl
  | step h1 _ ih => exact .step (hf _ _ h1) ih

theorem itTerm_cong {f : Tm S} (hf : TmVal f) : ∀ (n k : Nat) {a a' : Tm S}, Star Red a a' →
    Star Red (itTerm f k n a) (itTerm f k n a')
  | 0, _, _, _, h => h
  | n + 1, k, a, a', h => by
    simp only [itTerm]
    exact itTerm_cong hf n (k + 1)
      (Star.lift (fun x => Tm.app f [.const (S.index k), x])
        (fun _ _ hr => .app_a hf (.tail .const (.head hr))) h)

theorem itTerm_steps {f : Tm S} (hf : TmVal f) {N : Nat} {us : Nat → Tm S}
    (hs : ∀ k, k < N → Star Red (.app f [.const (S.index k), us k]) (us (k + 1))) :
    ∀ m j, j + m ≤ N → Star Red (itTerm f j m (us j)) (us (j + m))
  | 0, j, _ => .refl
  | m + 1, j, hm => by
    simp only [itTerm]
    have h1 := itTerm_cong hf m (j + 1) (hs j (by omega))
    have h2 := itTerm_steps hf hs m (j + 1) (by omega)
    rw [show j + (m + 1) = j + 1 + m by omega]
    exact h1.trans h2

mutual
/-- **Evaluation by substitution is reduction to a value.** -/
theorem EvS.reds {t u : Tm S} (h : EvS t u) : Star Red t u ∧ TmVal u :=
  match h with
  | .const => ⟨.refl, .const⟩
  | .lam => ⟨.refl, .lam⟩
  | .tlam => ⟨.refl, .tlam⟩
  | .app (as := as) hf ha hl hb => by
    obtain ⟨r1, _⟩ := EvS.reds hf
    obtain ⟨r2, v2⟩ := EvSL.reds ha
    obtain ⟨r3, v3⟩ := EvS.reds hb
    refine ⟨?_, v3⟩
    refine (Star.lift (fun x => Tm.app x as) (fun _ _ hr => .app_f hr) r1).trans ?_
    refine (Star.lift (fun x => Tm.app (.lam _ _) x) (fun _ _ hr => .app_a .lam hr) r2).trans ?_
    exact .step (.beta v2 hl) r3
  | .tapp ht hb => by
    obtain ⟨r1, _⟩ := EvS.reds ht
    obtain ⟨r2, v2⟩ := EvS.reds hb
    exact ⟨(Star.lift Tm.tapp (fun _ _ hr => .tapp_t hr) r1).trans (.step .tbeta r2), v2⟩
  | .tuple hl => by
    obtain ⟨r, v⟩ := EvSL.reds hl
    exact ⟨Star.lift Tm.tuple (fun _ _ hr => .tuple hr) r, .tuple v⟩
  | .proj (k := k) ht hk => by
    obtain ⟨r, v⟩ := EvS.reds ht
    cases v with
    | tuple vs =>
      exact ⟨(Star.lift (Tm.proj k) (fun _ _ hr => .proj_t hr) r).trans (.single (.proj vs hk)),
        vs _ (List.mem_of_getElem? hk)⟩
  | .if_true (a := a) (b := b) hc ha => by
    obtain ⟨r1, _⟩ := EvS.reds hc
    obtain ⟨r2, v2⟩ := EvS.reds ha
    exact ⟨(Star.lift (fun x => Tm.ite x a b) (fun _ _ hr => .ite_c hr) r1).trans
      (.step .ite_t r2), v2⟩
  | .if_false (a := a) (b := b) hc hb => by
    obtain ⟨r1, _⟩ := EvS.reds hc
    obtain ⟨r2, v2⟩ := EvS.reds hb
    exact ⟨(Star.lift (fun x => Tm.ite x a b) (fun _ _ hr => .ite_c hr) r1).trans
      (.step .ite_f r2), v2⟩
  | .un (o := o) ht => by
    obtain ⟨r, _⟩ := EvS.reds ht
    exact ⟨(Star.lift (Tm.un o) (fun _ _ hr => .un_t hr) r).trans (.single .un), .const⟩
  | .bin (o := o) (b := b) (c₁ := c₁) ha hb => by
    obtain ⟨r1, _⟩ := EvS.reds ha
    obtain ⟨r2, _⟩ := EvS.reds hb
    exact ⟨((Star.lift (fun x => Tm.bin o x b) (fun _ _ hr => .bin_l hr) r1).trans
      (Star.lift (fun x => Tm.bin o (.const c₁) x) (fun _ _ hr => .bin_r .const hr) r2)).trans
      (.single .bin), .const⟩
  | .pbin (o := o) (b := b) (c₁ := c₁) ha hb hp => by
    obtain ⟨r1, _⟩ := EvS.reds ha
    obtain ⟨r2, _⟩ := EvS.reds hb
    exact ⟨((Star.lift (fun x => Tm.pbin o x b) (fun _ _ hr => .pbin_l hr) r1).trans
      (Star.lift (fun x => Tm.pbin o (.const c₁) x) (fun _ _ hr => .pbin_r .const hr) r2)).trans
      (.single (.pbin hp)), .const⟩
  | .cast (b := b) ht => by
    obtain ⟨r, _⟩ := EvS.reds ht
    exact ⟨(Star.lift (Tm.cast b) (fun _ _ hr => .cast_t hr) r).trans (.single .cast), .const⟩
  | .iter (ta := ta) (tf := tf) (c := c) (xs := xs) (b := b) (us := us) hn ha hf hl hs hu => by
    obtain ⟨r1, _⟩ := EvS.reds hn
    obtain ⟨r2, v2⟩ := EvS.reds ha
    obtain ⟨r3, _⟩ := EvS.reds hf
    have hv : ∀ k, k ≤ S.count c → TmVal (us k) := by
      intro k
      induction k with
      | zero => intro _; exact v2
      | succ k _ => intro hk; exact (EvS.reds (hs k hk)).2
    have hstep : ∀ k, k < S.count c →
        Star Red (.app (.lam xs b) [.const (S.index k), us k]) (us (k + 1)) := by
      intro k hk
      refine .step (.beta ?_ (by simp [hl])) (EvS.reds (hs k hk)).1
      intro u hu
      simp only [List.mem_cons, List.not_mem_nil, or_false] at hu
      rcases hu with rfl | rfl
      · exact .const
      · exact hv k (by omega)
    subst hu
    refine ⟨?_, hv _ (Nat.le_refl _)⟩
    refine (Star.lift (fun x => Tm.iter x ta tf) (fun _ _ hr => .iter_n hr) r1).trans ?_
    refine (Star.lift (fun x => Tm.iter (.const c) x tf) (fun _ _ hr => .iter_a .const hr) r2).trans ?_
    refine (Star.lift (fun x => Tm.iter (.const c) (us 0) x)
      (fun _ _ hr => .iter_f .const v2 hr) r3).trans ?_
    refine .step (.iter v2) ?_
    have := itTerm_steps .lam hstep (S.count c) 0 (by omega)
    simpa using this
termination_by structural h
theorem EvSL.reds {ts us : List (Tm S)} (h : EvSL ts us) :
    Star RedL ts us ∧ ∀ u ∈ us, TmVal u :=
  match h with
  | .nil => ⟨.refl, fun _ h => (by cases h)⟩
  | .cons (ts := ts) (u := u) h1 h2 => by
    obtain ⟨r1, v1⟩ := EvS.reds h1
    obtain ⟨r2, v2⟩ := EvSL.reds h2
    refine ⟨(Star.lift (fun x => x :: ts) (fun _ _ hr => .head hr) r1).trans
      (Star.lift (fun x => u :: x) (fun _ _ hr => .tail v1 hr) r2), fun w hw => ?_⟩
    cases hw with
    | head => exact v1
    | tail _ hw => exact v2 w hw
termination_by structural h
end

/-- **The tests reduce to `true`.**  In an admitted program with clause 2b
whose tests hold, the image of every test, closed by its let chain, reduces
in zero or more steps to `true`. -/
theorem program_tests_reduce (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    (hC : Coherent p.decls) (hh : p.holds) :
    ItemsWith (fun pre tds t => ∀ tt, Tr pre [] [] t (.atom S.bool) tt →
      Star Red (letChain 0 tds tt) (.const S.tt)) [] [] p.items :=
  ItemsWith.mono (fun _ _ _ h tt htr => (EvS.reds ((h tt htr _).2 rfl)).1) _ _ _
    (program_tests_true_subst p had hU hC hh)

end Jlt.Featherweight
