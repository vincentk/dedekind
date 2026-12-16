import Jlt.Templates

/-!
# The hypotheses of `Jlt.Templates` have a model with two values

A check that `NormalForms` and `Adequate` do not force all values to be
equal: a signature with two constants, values the booleans, a program
without definitions, terms with a value, a field call and an opaque term
`junk`, and the normal form that keeps values and reduces inside field calls.
Calls and uses go to `junk`.  Every hypothesis is proved here, and the two
values have distinct images.  The model is small: with no definitions, the
two β hypotheses hold vacuously.
-/

set_option autoImplicit false

namespace Jlt.Model
open Jlt.Templates

/-- Two constants, `true` and `false`, without parts. -/
def S : Sig := { Form := Bool, arity := fun _ => 0 }

/-- The standard gives a constant its value. -/
def St : Std S := { Val := Bool, op := fun φ _ => some φ }

inductive Tm : Type where
  | val : Bool → Tm
  | fld : Nat → (k : Nat) → (Fin k → Tm) → Tm
  | junk : Tm

def nf : Tm → Tm
  | .val b => .val b
  | .fld r k ts => .fld r k (fun j => nf (ts j))
  | .junk => .junk

theorem nf_idem : ∀ t, nf (nf t) = nf t := by
  intro t
  induction t with
  | val b => rfl
  | fld r k ts ih => simp only [nf, ih]
  | junk => rfl

theorem nf_fld (r k : Nat) (ts : Fin k → Tm) :
    nf (.fld r k ts) = nf (.fld r k (fun j => nf (ts j))) := by
  simp only [nf, nf_idem]

def T : Tgt S St where
  Tm := Tm
  cl := fun φ _ => .val φ
  call := fun _ _ _ => .junk
  fld := .fld
  use := fun _ _ _ _ => .junk
  nf := nf
  img := .val

theorem normalForms : NormalForms T [] where
  nf_idem := nf_idem
  nf_cl := fun _ _ => rfl
  nf_call := fun _ _ _ => rfl
  nf_fld := nf_fld
  nf_use := fun _ _ _ _ => rfl
  nf_rec := fun _ _ _ _ _ _ => rfl
  beta_call := fun _ _ _ _ h => by simp at h
  beta_use := fun _ _ _ _ _ h => by simp at h
  nf_img := fun _ => rfl
  img_inj := fun _ _ h => by cases h; rfl

theorem adequate : Adequate T where
  total := fun φ _ => ⟨φ, rfl⟩
  agrees := fun φ _ v h => by cases h; rfl

/-- The two values are distinct, and so are their images. -/
theorem two_values : (true : St.Val) ≠ false ∧ T.img true ≠ T.img false :=
  ⟨Bool.noConfusion, fun h => Bool.noConfusion (Tm.val.inj h)⟩

/-- The theorem applies: the test `true` has the value `true`, and its meaning
is its image. -/
example : ∃ v, Eval St [] Fin.elim0 (.form (S := S) true Fin.elim0) v ∧
    (∀ w, Eval St [] Fin.elim0 (.form (S := S) true Fin.elim0) w → w = v) ∧
    T.nf (image T .own Fin.elim0 (.form (S := S) true Fin.elim0)) = T.img v :=
  adequacy_test T [] normalForms adequate (fun _ _ h => by simp at h) _
    (fun j => j.elim0) (fun _ _ h => by obtain ⟨j, _⟩ := h; exact j.elim0)

end Jlt.Model
