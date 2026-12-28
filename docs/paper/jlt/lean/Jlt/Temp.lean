import Jlt.Machine

/-!
# Releasing a temporary at return cannot be observed

The standard: "A temporary object bound to a reference parameter in a function
call persists until the completion of the full-expression containing the call"
([class.temporary]/6.9).  It also leaves open whether "the lifetime of a
parameter ends when the function in which it is defined returns or at the end
of the enclosing full-expression" ([expr.call]/6).  `Machine.Run` takes the
earliest choice for both: at return it releases all the storage the call
obtained (`Machine.run_store`).

`RunL`, the letter-machine, takes the latest.  It differs from `Run` in one
place: at return it releases only what the body obtained, the temporaries of
the body's own full-expression, and keeps the call's objects, its parameters and
the temporaries bound to its references, on the store.  A run of an expression
therefore leaves the store it started from with objects appended
(`runL_prefix`), and `Full`, the end of the full-expression, drops them.

* `toL`, `ofL`: a run of `Run` is a run of `RunL` with objects left over, and
  back, from any frame and store that hold the same values of the parameters.
* `agree`, `full_iff`: from a frame whose objects are alive, `Run` and `RunL`
  give the same value; at the level of full-expressions the value and the final
  store are identical.

Why no run can tell them apart, made visible in `toL` and `ofL`: a rule reads
only through the frame (`read`), and the frame of a call names the objects of
that call, below which the store is never changed; after the call returns, its
frame is gone, so nothing names the objects it obtained, and no rule lets a
reference or an address outlive the call.  Reading has no effect, so a read
from a longer store reads the same value (`Machine.get_of_prefix`).  The values
are atoms (and in `Jlt.Record` tuples of them), which have no destructor, so
there is no effect at destruction either ([class.temporary]/4: a temporary is
destroyed as the last step of the full-expression; [basic.stc.auto]/1:
automatic storage lasts until the block exits).
-/

set_option autoImplicit false

namespace Jlt.Temp

open Jlt.Templates Jlt.Machine

variable {S : Sig} {St : Std S}

/-- **The letter-machine.**  As `Machine.Run`, except at the return of a call:
the store after the call is the store after its objects were obtained (`alloc`),
not the store before.  The body's own temporaries are released, as the operand
of `return` is a full-expression ([intro.execution]/5, [stmt.return]/2); the
call's parameters and the temporaries bound to its references persist to the
end of the caller's full-expression ([class.temporary]/6.9, [expr.call]/6). -/
inductive RunL (St : Std S) (M : Modes) (ds : List (Defn S)) :
    {p : Nat} → (Fin p → Nat) → Store St → Tree S p → St.Val → Store St → Prop where
  | read {p : Nat} {ρ : Fin p → Nat} {σ : Store St} {v : St.Val} (i : Fin p) :
      σ[ρ i]? = some v → RunL St M ds ρ σ (.param i) v σ
  | form {p : Nat} {ρ : Fin p → Nat} {φ : S.Form} {args : Fin (S.arity φ) → Tree S p}
      {vs : Fin (S.arity φ) → St.Val} {v : St.Val} (σs : Fin (S.arity φ + 1) → Store St) :
      (∀ j, RunL St M ds ρ (σs j.castSucc) (args j) (vs j) (σs j.succ)) → St.op φ vs = some v →
      RunL St M ds ρ (σs 0) (.form φ args) v (σs (Fin.last _))
  | call {p : Nat} {ρ : Fin p → Nat} {f k : Nat} {args : Fin k → Tree S p}
      {vs : Fin k → St.Val} {d : Defn S} {v : St.Val} {σ' : Store St}
      (σs : Fin (k + 1) → Store St) :
      (∀ j, RunL St M ds ρ (σs j.castSucc) (args j) (vs j) (σs j.succ)) → ds[f]? = some d →
      (h : d.params = k) →
      RunL St M ds (fun i => (alloc (bindings M f ρ args) vs (σs (Fin.last k))).2 (Fin.cast h i))
        (alloc (bindings M f ρ args) vs (σs (Fin.last k))).1 d.body v σ' →
      RunL St M ds ρ (σs 0) (.call f k args) v
        (σ'.take (alloc (bindings M f ρ args) vs (σs (Fin.last k))).1.length)
  | cond_t {p : Nat} {ρ : Fin p → Nat} {σ σ₁ σ₂ : Store St} {c a b : Tree S p} {v w : St.Val} :
      RunL St M ds ρ σ c v σ₁ → St.truth v = some true → RunL St M ds ρ σ₁ a w σ₂ →
      RunL St M ds ρ σ (.cond c a b) w σ₂
  | cond_f {p : Nat} {ρ : Fin p → Nat} {σ σ₁ σ₂ : Store St} {c a b : Tree S p} {v w : St.Val} :
      RunL St M ds ρ σ c v σ₁ → St.truth v = some false → RunL St M ds ρ σ₁ b w σ₂ →
      RunL St M ds ρ σ (.cond c a b) w σ₂

/-- **A full-expression on the letter-machine**: the run, and at its end the
objects it left are destroyed ([class.temporary]/4). -/
def Full (St : Std S) (M : Modes) (ds : List (Defn S)) {p : Nat} (ρ : Fin p → Nat) (σ : Store St)
    (t : Tree S p) (v : St.Val) (σ' : Store St) : Prop :=
  ∃ σ'', RunL St M ds ρ σ t v σ'' ∧ σ' = σ''.take σ.length

/-! ## Proofs -/

variable {M : Modes} {ds : List (Defn S)}

theorem chain_prefix {α : Type} {k : Nat} (σs : Fin (k + 1) → List α)
    (h : ∀ j : Fin k, σs j.castSucc <+: σs j.succ) : ∀ j, σs 0 <+: σs j := by
  intro ⟨j, hj⟩
  induction j with
  | zero => exact List.prefix_refl _
  | succ j ih => exact (ih (by omega)).trans (h ⟨j, by omega⟩)

theorem chain_prefix_last {α : Type} {k : Nat} (σs : Fin (k + 1) → List α)
    (h : ∀ j : Fin k, σs j.castSucc <+: σs j.succ) : ∀ j, σs j <+: σs (Fin.last k) := by
  have : ∀ d j (hj : j < k + 1), j + d = k → σs ⟨j, hj⟩ <+: σs (Fin.last k) := by
    intro d
    induction d with
    | zero => intro j hj e; subst e; exact List.prefix_refl _
    | succ d ih => intro j hj e; exact (h ⟨j, by omega⟩).trans (ih (j + 1) (by omega) (by omega))
  intro ⟨j, hj⟩
  exact this (k - j) j hj (by omega)

/-- A frame that holds values in a store holds them in any longer store. -/
theorem holds_prefix {p : Nat} {ρ : Fin p → Nat} {σ σ' : Store St} {η : Fin p → St.Val}
    (h : σ <+: σ') (hη : Holds ρ σ η) : Holds ρ σ' η :=
  fun i => get_of_prefix h (hη i)

/-- **A run of the letter-machine only appends.**  The store after it is the
store before with objects on top: the temporaries and parameters of the calls
it made, which the full-expression has yet to destroy. -/
theorem runL_prefix {p : Nat} {ρ : Fin p → Nat} {σ σ' : Store St} {t : Tree S p} {v : St.Val}
    (r : RunL St M ds ρ σ t v σ') : σ <+: σ' := by
  induction r with
  | read => exact List.prefix_refl _
  | form σs _ _ ih => exact chain_prefix σs ih _
  | call σs _ _ _ _ iha ihb =>
    rw [← List.prefix_iff_eq_take.mp ihb]
    exact (chain_prefix σs iha _).trans (alloc_prefix _ _ _)
  | cond_t _ _ _ ihc iha => exact ihc.trans iha
  | cond_f _ _ _ ihc ihb => exact ihc.trans ihb

theorem binding_getL {p : Nat} {m : Mode} {t : Tree S p} {ρ : Fin p → Nat} {σ σ' : Store St}
    {v : St.Val} {l : Nat} (hl : binding m t ρ = some l) (r : RunL St M ds ρ σ t v σ') :
    σ[l]? = some v := by
  cases m <;> cases t <;> simp [binding] at hl
  subst hl
  cases r
  assumption

/-- The arguments of a call on the letter-machine, one after the other, each
from the store the one before left. -/
theorem build {k : Nat} (P : Fin k → Store St → Store St → Prop) :
    ∀ (σ₀ : Store St), (∀ j (σ₁ : Store St), σ₀ <+: σ₁ → ∃ τs, P j σ₁ (σ₁ ++ τs)) →
      ∃ σs : Fin (k + 1) → Store St, σs 0 = σ₀ ∧ (∀ j, P j (σs j.castSucc) (σs j.succ)) ∧
        σ₀ <+: σs (Fin.last k) := by
  induction k with
  | zero => intro σ₀ _; exact ⟨fun _ => σ₀, rfl, fun j => j.elim0, List.prefix_refl _⟩
  | succ k ih =>
    intro σ₀ h
    obtain ⟨τ, h0⟩ := h 0 σ₀ (List.prefix_refl _)
    obtain ⟨σs, e0, hs, hl⟩ := ih (fun j => P j.succ) (σ₀ ++ τ)
      (fun j σ₁ hp => h j.succ σ₁ ((List.prefix_append _ _).trans hp))
    refine ⟨Fin.cases (motive := fun _ => Store St) σ₀ σs, rfl, fun j => ?_, ?_⟩
    · refine Fin.cases ?_ (fun j => ?_) j
      · show P 0 σ₀ (σs 0); rw [e0]; exact h0
      · show P j.succ (σs j.castSucc) (σs j.succ); exact hs j
    · show σ₀ <+: σs (Fin.last k)
      exact (List.prefix_append _ _).trans hl

/-- **`Run` ⇒ `RunL`.**  A run of the machine is a run of the letter-machine,
from any frame and store holding the same values of the parameters, with
objects left over on top. -/
theorem toL {p : Nat} {ρ : Fin p → Nat} {σ σ' : Store St} {t : Tree S p} {v : St.Val}
    (r : Run St M ds ρ σ t v σ') :
    ∀ (η : Fin p → St.Val), Holds ρ σ η → ∀ (ρ' : Fin p → Nat) (σ₁ : Store St), Holds ρ' σ₁ η →
      ∃ τs, RunL St M ds ρ' σ₁ t v (σ₁ ++ τs) := by
  induction r with
  | read i hv =>
    intro η hη ρ' σ₁ hη'
    rw [hη i] at hv; cases hv
    exact ⟨[], by rw [List.append_nil]; exact .read i (hη' i)⟩
  | form σs hargs hop ih =>
    intro η hη ρ' σ₁ hη'
    have hc := chain_const σs (fun j => run_store (hargs j))
    obtain ⟨σs', e0, hs, hl⟩ := build _ σ₁ (fun j σ₂ hp =>
      ih j η (by rw [hc]; exact hη) ρ' σ₂ (holds_prefix hp hη'))
    obtain ⟨τs, e⟩ := hl
    have r := RunL.form σs' hs hop
    rw [e0, ← e] at r
    exact ⟨τs, r⟩
  | @call _ ρ f k args vs d v _ σs hargs hd h _ iha ihb =>
    intro η hη ρ' σ₁ hη'
    have hc := chain_const σs (fun j => run_store (hargs j))
    obtain ⟨σs', e0, hs, hl⟩ := build _ σ₁ (fun j σ₂ hp =>
      iha j η (by rw [hc]; exact hη) ρ' σ₂ (holds_prefix hp hη'))
    have hA : Holds (fun i => (alloc (bindings M f ρ args) vs (σs (Fin.last k))).2 (Fin.cast h i))
        (alloc (bindings M f ρ args) vs (σs (Fin.last k))).1 (fun i => vs (Fin.cast h i)) :=
      fun i => alloc_get _ _ _ (fun j l hl => by
        have := binding_get hl (hargs j); rwa [hc, ← hc (Fin.last k)] at this) (Fin.cast h i)
    have hA' : Holds (fun i => (alloc (bindings M f ρ' args) vs (σs' (Fin.last k))).2 (Fin.cast h i))
        (alloc (bindings M f ρ' args) vs (σs' (Fin.last k))).1 (fun i => vs (Fin.cast h i)) :=
      fun i => alloc_get _ _ _ (fun j l hl =>
        get_of_prefix (chain_prefix_last σs' (fun j => runL_prefix (hs j)) _) (binding_getL hl (hs j)))
        (Fin.cast h i)
    obtain ⟨τb, rb⟩ := ihb _ hA _ _ hA'
    have r := RunL.call σs' hs hd h rb
    rw [List.take_left, e0] at r
    obtain ⟨τs, e⟩ := hl.trans (alloc_prefix (bindings M f ρ' args) vs _)
    rw [← e] at r
    exact ⟨τs, r⟩
  | cond_t rc ht _ ihc iha =>
    intro η hη ρ' σ₁ hη'
    obtain ⟨τ₁, r₁⟩ := ihc η hη ρ' σ₁ hη'
    obtain ⟨τ₂, r₂⟩ := iha η (by rw [run_store rc]; exact hη) ρ' (σ₁ ++ τ₁)
      (holds_prefix (List.prefix_append _ _) hη')
    exact ⟨τ₁ ++ τ₂, by rw [← List.append_assoc]; exact .cond_t r₁ ht r₂⟩
  | cond_f rc hf _ ihc ihb =>
    intro η hη ρ' σ₁ hη'
    obtain ⟨τ₁, r₁⟩ := ihc η hη ρ' σ₁ hη'
    obtain ⟨τ₂, r₂⟩ := ihb η (by rw [run_store rc]; exact hη) ρ' (σ₁ ++ τ₁)
      (holds_prefix (List.prefix_append _ _) hη')
    exact ⟨τ₁ ++ τ₂, by rw [← List.append_assoc]; exact .cond_f r₁ hf r₂⟩

/-- **`RunL` ⇒ `Run`.**  A run of the letter-machine is a run of the machine,
from any frame and store holding the same values of the parameters, and the
machine leaves the store as it found it. -/
theorem ofL {p : Nat} {ρ' : Fin p → Nat} {σ₁ σ₁' : Store St} {t : Tree S p} {v : St.Val}
    (r : RunL St M ds ρ' σ₁ t v σ₁') :
    ∀ (η : Fin p → St.Val), Holds ρ' σ₁ η → ∀ (ρ : Fin p → Nat) (σ : Store St), Holds ρ σ η →
      Run St M ds ρ σ t v σ := by
  induction r with
  | read i hv =>
    intro η hη' ρ σ hη
    rw [hη' i] at hv; cases hv
    exact .read i (hη i)
  | form σs hargs hop ih =>
    intro η hη' ρ σ hη
    exact .form (fun _ => σ) (fun j => ih j η
      (holds_prefix (chain_prefix σs (fun j => runL_prefix (hargs j)) _) hη') ρ σ hη) hop
  | @call _ ρ' f k args vs d v _ σs hargs hd h _ iha ihb =>
    intro η hη' ρ σ hη
    have ra : ∀ j, Run St M ds ρ σ (args j) (vs j) σ := fun j => iha j η
      (holds_prefix (chain_prefix σs (fun j => runL_prefix (hargs j)) _) hη') ρ σ hη
    have hA' : Holds (fun i => (alloc (bindings M f ρ' args) vs (σs (Fin.last k))).2 (Fin.cast h i))
        (alloc (bindings M f ρ' args) vs (σs (Fin.last k))).1 (fun i => vs (Fin.cast h i)) :=
      fun i => alloc_get _ _ _ (fun j l hl =>
        get_of_prefix (chain_prefix_last σs (fun j => runL_prefix (hargs j)) _) (binding_getL hl (hargs j)))
        (Fin.cast h i)
    have hA : Holds (fun i => (alloc (bindings M f ρ args) vs σ).2 (Fin.cast h i))
        (alloc (bindings M f ρ args) vs σ).1 (fun i => vs (Fin.cast h i)) :=
      fun i => alloc_get _ _ σ (fun j _ hl => binding_get hl (ra j)) (Fin.cast h i)
    exact run_call ra hd h (ihb _ hA' _ _ hA)
  | cond_t rc ht _ ihc iha =>
    intro η hη' ρ σ hη
    exact .cond_t (ihc η hη' ρ σ hη) ht (iha η (holds_prefix (runL_prefix rc) hη') ρ σ hη)
  | cond_f rc hf _ ihc ihb =>
    intro η hη' ρ σ hη
    exact .cond_f (ihc η hη' ρ σ hη) hf (ihb η (holds_prefix (runL_prefix rc) hη') ρ σ hη)

/-- **The two machines agree.**  From a frame whose parameters' objects are
alive, an expression runs to `v` on the machine exactly when it runs to `v` on
the letter-machine with objects left over; the machine leaves the store as it
was. -/
theorem agree {p : Nat} {ρ : Fin p → Nat} {σ σ' : Store St} {t : Tree S p} {v : St.Val}
    {η : Fin p → St.Val} (hσ : Holds ρ σ η) :
    Run St M ds ρ σ t v σ' ↔ σ' = σ ∧ ∃ τs, RunL St M ds ρ σ t v (σ ++ τs) := by
  constructor
  · intro r
    exact ⟨run_store r, toL r η hσ ρ σ hσ⟩
  · rintro ⟨rfl, τs, r⟩
    exact ofL r η hσ ρ _ hσ

/-- **At the level of full-expressions the two are one**: the same value and
the same final store.  Releasing a temporary at the return of its call, as the
machine does, cannot be observed. -/
theorem full_iff {p : Nat} {ρ : Fin p → Nat} {σ σ' : Store St} {t : Tree S p} {v : St.Val}
    {η : Fin p → St.Val} (hσ : Holds ρ σ η) :
    Run St M ds ρ σ t v σ' ↔ Full St M ds ρ σ t v σ' := by
  rw [agree hσ]
  constructor
  · rintro ⟨rfl, τs, r⟩
    exact ⟨_, r, by rw [List.take_left]⟩
  · rintro ⟨σ'', r, rfl⟩
    obtain ⟨τs, rfl⟩ := runL_prefix r
    exact ⟨by rw [List.take_left], τs, r⟩

/-- A test at namespace scope, as `Machine.flip_test`: no parameters. -/
theorem full_iff_top {σ σ' : Store St} {t : Tree S 0} {v : St.Val} :
    Run St M ds Fin.elim0 σ t v σ' ↔ Full St M ds Fin.elim0 σ t v σ' :=
  full_iff (η := Fin.elim0) (fun i => i.elim0)

/-- **Listing 1 on the letter-machine**: `flip(flip(0_b)) == 0_b`, whose
arguments are temporaries kept to the end of the full-expression, is true, and
leaves the empty store. -/
theorem flip_test_full : Full Machine.std Machine.modes Machine.prog Fin.elim0 [] Machine.test
    (Machine.Val.truth true) [] :=
  full_iff_top.mp Machine.flip_test

end Jlt.Temp
