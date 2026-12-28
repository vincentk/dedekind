import Jlt.Typed

/-!
# The shape of a record's field, guards through the conditional, and `if` as sugar

Three decisions of `NOTES.md`, each set here without changing a definition
elsewhere.

* A, the shape of a field.  At an instance of a template, each call the
  constraint names stands for one operator or one function of the program,
  applied to the arguments the constraint lists, in that order, each once.
  `Shaped`, `Simple`; `inst_ren`, `stmt_inst_ren`: at such a record,
  instantiation renames each field node into an operator or call node over the
  same argument trees, so no argument is duplicated or dropped; `field_form`:
  a field call then runs exactly as the operator applied to its arguments.
  `rec_simple`, `req_simple`: the records of Listings 2 and 3 have this shape,
  on the fields their constraints name; `times_ren`: `times` at Listing 3's
  record is so renamed.
* B, guards.  `GTy` accepts a partial operator only in the branch of a
  conditional whose test compares its divisor with zero, where the divisor is
  not zero.  `gty_sem`: an accepted, typed tree runs (`Typed.Sem`), so the side
  condition of `Typed.st_total` is discharged by typing.  `euclid_callSem`:
  Euclid's call operator, by typing and not by evaluation; `mod_bare`: a bare
  `a % b` is refused.
* C, `if` as sugar.  `ite_ret`, `ite_assign`: an `if` whose branches both
  return, or both assign the same variable, runs exactly as the conditional.
  `desug_iff`: rewriting every such `if` keeps every run.
-/

set_option autoImplicit false

namespace Jlt.Shape

open Jlt.Templates Jlt.Local
open Jlt.Machine (Modes Store)

variable {S : Sig} {St : Std S}

/-! ## A. The shape of a record's field -/

/-- What a field may be at an instance: one operator `φ` of `m` operands, or a
call of the function `g`.  C++ resolves a required expression to one of these
([over.match.oper]/2, [over.call.func]); a larger expression is a named
function. -/
inductive Head (S : Sig) (m : Nat) where
  | form (φ : S.Form) (h : S.arity φ = m)
  | call (g : Nat)

/-- The head applied to argument trees, each in its place. -/
def Head.app {m p : Nat} : Head S m → (Fin m → Tree S p) → Tree S p
  | .form φ h, as => .form φ (fun j => as (Fin.cast h j))
  | .call g, as => .call g m as

/-- The head applied to its own parameters, in order: the field as a tree. -/
def Head.tree {m : Nat} (h : Head S m) : Tree S m := h.app (fun j => .param j)

/-- Every field the constraint names (`nm`) is the head `hd` at its parameters. -/
def Shaped (hd : Nat → (m : Nat) → Head S m) (nm : Nat → Nat → Prop)
    (fs : Nat → (m : Nat) → Tree S m) : Prop :=
  ∀ r m, nm r m → fs r m = (hd r m).tree

/-- **A simple record**: each field the constraint names is one operator or
one call at its parameters, in order, each once.  The entries beyond the named
fields are not constrained: in this encoding they are constants the body never
calls. -/
def Simple (nm : Nat → Nat → Prop) (fs : Nat → (m : Nat) → Tree S m) : Prop :=
  ∃ hd, Shaped hd nm fs

theorem subst_tree {m p : Nat} (h : Head S m) (τ : Fin m → Tree S p) :
    Tree.subst τ h.tree = h.app τ := by
  cases h <;> rfl

/-- Each field node renamed into its head over the same argument trees. -/
def renT (hd : Nat → (m : Nat) → Head S m) : {p : Nat} → Tree S p → Tree S p
  | _, .param i => .param i
  | _, .call f k args => .call f k (fun j => renT hd (args j))
  | _, .form φ args => .form φ (fun j => renT hd (args j))
  | _, .field r k args => (hd r k).app (fun j => renT hd (args j))
  | _, .use f k gs args => .use f k (fun r m => renT hd (gs r m)) (fun j => renT hd (args j))
  | _, .cond c a b => .cond (renT hd c) (renT hd a) (renT hd b)
  | _, .loop f k gs n z cs =>
      .loop f k (fun r m => renT hd (gs r m)) (renT hd n) (renT hd z) (fun j => renT hd (cs j))

/-- `renT` at each tree of a statement. -/
def renS (hd : Nat → (m : Nat) → Head S m) : {n : Nat} → Stmt S n → Stmt S n
  | _, .ret t => .ret (renT hd t)
  | _, .skip => .skip
  | _, .decl t s => .decl (renT hd t) (renS hd s)
  | _, .assign i t => .assign i (renT hd t)
  | _, .seq a b => .seq (renS hd a) (renS hd b)
  | _, .ite c a b => .ite (renT hd c) (renS hd a) (renS hd b)
  | _, .loop c s => .loop (renT hd c) (renS hd s)

/-- **Instantiation is renaming.**  Where every field the tree calls is a head
at its parameters, `Tree.inst` puts no tree into another: it replaces each field
node by its head over the same argument trees.  So each argument of each field
call stays in the instance exactly once, in its place, as in a call. -/
theorem inst_ren (hd : Nat → (m : Nat) → Head S m) (fs : Nat → (m : Nat) → Tree S m) {p : Nat}
    (t : Tree S p) (h : ∀ r m, t.Uses r m → fs r m = (hd r m).tree) : Tree.inst fs t = renT hd t := by
  induction t with
  | param i => rfl
  | call f k args ih =>
    simp only [Tree.inst, renT]; congr; funext j
    exact ih j (fun r m hu => h r m ⟨j, hu⟩)
  | form φ args ih =>
    simp only [Tree.inst, renT]; congr; funext j
    exact ih j (fun r m hu => h r m ⟨j, hu⟩)
  | field r k args ih =>
    simp only [Tree.inst, renT]
    rw [h r k (Or.inl ⟨rfl, rfl⟩), subst_tree]; congr; funext j
    exact ih j (fun r' m hu => h r' m (Or.inr ⟨j, hu⟩))
  | use f k gs args ihg ih =>
    simp only [Tree.inst, renT]; congr
    · funext r m; exact ihg r m (fun r' m' hu => h r' m' (Or.inl ⟨r, m, hu⟩))
    · funext j; exact ih j (fun r m hu => h r m (Or.inr ⟨j, hu⟩))
  | cond c a b ihc iha ihb =>
    simp only [Tree.inst, renT]
    rw [ihc (fun r m hu => h r m (Or.inl hu)), iha (fun r m hu => h r m (Or.inr (Or.inl hu))),
      ihb (fun r m hu => h r m (Or.inr (Or.inr hu)))]
  | loop f k gs n z cs ihg ihn ihz ihc =>
    simp only [Tree.inst, renT]
    rw [ihn (fun r m hu => h r m (Or.inr (Or.inl hu))),
      ihz (fun r m hu => h r m (Or.inr (Or.inr (Or.inl hu))))]
    congr
    · funext r m; exact ihg r m (fun r' m' hu => h r' m' (Or.inl ⟨r, m, hu⟩))
    · funext j; exact ihc j (fun r m hu => h r m (Or.inr (Or.inr (Or.inr ⟨j, hu⟩))))

/-- **Instantiation is renaming**, for a body that is a statement. -/
theorem stmt_inst_ren (hd : Nat → (m : Nat) → Head S m) (fs : Nat → (m : Nat) → Tree S m) {n : Nat}
    (s : Stmt S n) (h : Typed.allT (fun _ t => ∀ r m, t.Uses r m → fs r m = (hd r m).tree) s) :
    s.inst fs = renS hd s := by
  induction s with
  | ret t => exact congrArg Stmt.ret (inst_ren hd fs t h)
  | skip => rfl
  | decl t s ih => simp only [Stmt.inst, renS]; rw [inst_ren hd fs t h.1, ih h.2]
  | assign i t => exact congrArg (Stmt.assign i) (inst_ren hd fs t h)
  | seq a b iha ihb => simp only [Stmt.inst, renS]; rw [iha h.1, ihb h.2]
  | ite c a b iha ihb => simp only [Stmt.inst, renS]; rw [inst_ren hd fs c h.1, iha h.2.1, ihb h.2.2]
  | loop c s ih => simp only [Stmt.inst, renS]; rw [inst_ren hd fs c h.1, ih h.2]

/-- At a simple record, a body that calls only named fields is instantiated by
renaming.  This is `Generic.field_by_value` for every field call of a body at
once, with no hypothesis that the arguments have values. -/
theorem stmt_inst_simple {hd : Nat → (m : Nat) → Head S m} {nm : Nat → Nat → Prop}
    {fs : Nat → (m : Nat) → Tree S m} (hs : Shaped hd nm fs) {n : Nat} (s : Stmt S n)
    (hu : Typed.allT (fun _ t => ∀ r m, t.Uses r m → nm r m) s) : s.inst fs = renS hd s := by
  refine stmt_inst_ren hd fs s ?_
  induction s with
  | ret t => exact fun r m u => hs r m (hu r m u)
  | skip => trivial
  | decl t s ih => exact ⟨fun r m u => hs r m (hu.1 r m u), ih hu.2⟩
  | assign i t => exact fun r m u => hs r m (hu r m u)
  | seq a b iha ihb => exact ⟨iha hu.1, ihb hu.2⟩
  | ite c a b iha ihb => exact ⟨fun r m u => hs r m (hu.1 r m u), iha hu.2.1, ihb hu.2.2⟩
  | loop c s ih => exact ⟨fun r m u => hs r m (hu.1 r m u), ih hu.2⟩

section Field

variable {M : Modes} {ds : List (Fn S)} {n : Nat} {F : Frame n} {σ σ' : Store St}
  {fs : Nat → (m : Nat) → Tree S m} {r k : Nat} {args : Fin k → Tree S n}

/-- **By name is by value, for a call.**  Where the field is a call of `g`, the
instantiated field call is that call of `g` at the instantiated arguments: the
machine evaluates each once, in order, and then the body of `g`
([expr.call]/7). -/
theorem field_call {g : Nat} (hf : fs r k = (Head.call g).tree) {o : Res St.Val} :
    X St M ds F σ (.ex (Tree.inst fs (.field r k args))) o σ' ↔
      X St M ds F σ (.ex (.call g k (fun j => Tree.inst fs (args j)))) o σ' := by
  simp only [Tree.inst]; rw [hf, subst_tree]; rfl

/-- **By name is by value, for an operator.**  Where the field is the operator
`φ`, the instantiated field call has the value `v` exactly when the arguments
run to values `vs`, each once and in order, and `φ` at `vs` gives `v`
([expr.pre]/4, [intro.execution]/10). -/
theorem field_form {φ : S.Form} {h : S.arity φ = k} (hf : fs r k = (Head.form φ h).tree) {v : St.Val} :
    X St M ds F σ (.ex (Tree.inst fs (.field r k args))) (.val v) σ' ↔
      ∃ (σs : Fin (S.arity φ + 1) → Store St) (vs : Fin (S.arity φ) → St.Val), σs 0 = σ ∧
        (∀ j, X St M ds F (σs j.castSucc) (.ex (Tree.inst fs (args (Fin.cast h j)))) (.val (vs j))
          (σs j.succ)) ∧ St.op φ vs = some v ∧ σ' = σs (Fin.last _) := by
  simp only [Tree.inst]; rw [hf, subst_tree]
  constructor
  · intro r; cases r with
    | form σs h0 hargs hop => exact ⟨σs, _, h0, hargs, hop, rfl⟩
  · rintro ⟨σs, vs, h0, hargs, hop, rfl⟩; exact .form σs h0 hargs hop

end Field

/-- **Listing 3's record is simple**: `f(a)` is a call of the call operator `g`. -/
theorem rec_simple (g : Nat) : Shaped (fun _ _ => .call g) (fun r m => r = 0 ∧ m = 2) (Record.rec g) := by
  rintro r m ⟨rfl, rfl⟩; rfl

theorem two_noUse {p q : Nat} (a b : Fin p) (r m : Nat) (j : Fin q) :
    ¬ (two (Tree.param (S := S) a) (.param b) j).Uses r m := by
  unfold two; split <;> exact id

/-- **`times` at Listing 3's record is renamed, not substituted**: its one field
call `f(x)` becomes the call `g(f, x)`, each argument once. -/
theorem times_ren (g : Nat) :
    Record.timesBody.inst (Record.rec g) = renS (fun _ _ => .call g) Record.timesBody := by
  refine stmt_inst_simple (rec_simple g) _ ⟨⟨fun r m h => ?_, fun r m h => ?_, fun r m h => ?_,
    fun r m h => ?_⟩, fun r m h => ?_⟩
  · obtain ⟨j, _⟩ := h; exact j.elim0
  · obtain ⟨j, h⟩ := h; exact (two_noUse _ _ r m j h).elim
  · rcases h with ⟨rfl, rfl⟩ | ⟨j, h⟩
    · exact ⟨rfl, rfl⟩
    · exact (two_noUse _ _ r m j h).elim
  · obtain ⟨_, h⟩ := h; exact h.elim
  · exact h.elim

/-- **Listing 2's record is simple**: `~a` is the operator `φ` at `a`. -/
theorem req_simple (φ : Count.Form) (hφ : Count.sig.arity φ = 1) :
    Simple (fun r m => r = 0 ∧ m = 1) (Generic.req φ) := by
  refine ⟨fun _ m => if h : m = 1 then .form φ (hφ.trans h.symm) else .call 0, ?_⟩
  rintro r m ⟨rfl, rfl⟩
  simp only [Generic.req, Head.tree, Head.app, and_self, dite_true]
  congr 1; funext j; congr 1; obtain ⟨j, hj⟩ := j; apply Fin.ext; simp only [Fin.val_cast]; rw [hφ] at hj; omega

/-! ## C. `if … else` as sugar for the conditional -/

section Sugar

variable {M : Modes} {ds : List (Fn S)}

/-- **`if (c) return a; else return b;` is `return c ? a : b;`** on the machine:
the same outcome and the same store, from every frame and store.  Both evaluate
`c` once and then only the selected branch ([stmt.if]/1, [expr.cond]/1). -/
theorem ite_ret {n : Nat} {F : Frame n} {σ σ' : Store St} {c a b : Tree S n} {o : Res St.Val} :
    X St M ds F σ (.st (.ite c (.ret a) (.ret b))) o σ' ↔ X St M ds F σ (.st (.ret (.cond c a b))) o σ' := by
  constructor
  · intro r; cases r with
    | ite_t rc ht ra => cases ra with | ret ra => exact .ret (.cond_t rc ht ra)
    | ite_f rc hf rb => cases rb with | ret rb => exact .ret (.cond_f rc hf rb)
  · intro r; cases r with
    | ret r => cases r with
      | cond_t rc ht ra => exact .ite_t rc ht (.ret ra)
      | cond_f rc hf rb => exact .ite_f rc hf (.ret rb)

/-- **`if (c) x = a; else x = b;` is `x = c ? a : b;`** on the machine. -/
theorem ite_assign {n : Nat} {F : Frame n} {σ σ' : Store St} {c a b : Tree S n} {i : Fin n}
    {o : Res St.Val} :
    X St M ds F σ (.st (.ite c (.assign i a) (.assign i b))) o σ' ↔
      X St M ds F σ (.st (.assign i (.cond c a b))) o σ' := by
  constructor
  · intro r; cases r with
    | ite_t rc ht ra => cases ra with | assign ra hw hb => exact .assign (.cond_t rc ht ra) hw hb
    | ite_f rc hf rb => cases rb with | assign rb hw hb => exact .assign (.cond_f rc hf rb) hw hb
  · intro r; cases r with
    | assign r hw hb => cases r with
      | cond_t rc ht ra => exact .ite_t rc ht (.assign ra hw hb)
      | cond_f rc hf rb => exact .ite_f rc hf (.assign rb hw hb)

/-- **The admitted `if`**: both branches return, or both assign the same
variable.  An `if` without `else` is `ite c s skip` (`Local.X`), and `skip` is
neither, so it is outside this shape and has no meaning in the kernel; an early
return is written with the rest of the body in the `else`. -/
inductive Adm : {n : Nat} → Stmt S n → Prop where
  | ret {n : Nat} (t : Tree S n) : Adm (.ret t)
  | skip {n : Nat} : Adm (Stmt.skip : Stmt S n)
  | decl {n : Nat} (t : Tree S n) {s : Stmt S (n + 1)} : Adm s → Adm (.decl t s)
  | assign {n : Nat} (i : Fin n) (t : Tree S n) : Adm (.assign i t)
  | seq {n : Nat} {a b : Stmt S n} : Adm a → Adm b → Adm (.seq a b)
  | loop {n : Nat} (c : Tree S n) {s : Stmt S n} : Adm s → Adm (.loop c s)
  | iteR {n : Nat} (c a b : Tree S n) : Adm (.ite c (.ret a) (.ret b))
  | iteA {n : Nat} (c : Tree S n) (i : Fin n) (a b : Tree S n) : Adm (.ite c (.assign i a) (.assign i b))

/-- Each admitted `if` rewritten into the conditional. -/
def desug : {n : Nat} → Stmt S n → Stmt S n
  | _, .decl t s => .decl t (desug s)
  | _, .seq a b => .seq (desug a) (desug b)
  | _, .loop c s => .loop c (desug s)
  | _, .ite c (.ret a) (.ret b) => .ret (.cond c a b)
  | _, .ite c (.assign i a) (.assign j b) =>
      if i = j then .assign i (.cond c a b) else .ite c (.assign i a) (.assign j b)
  | _, s => s

theorem seq_mono {n : Nat} {F : Frame n} {a b a' b' : Stmt S n}
    (ha : ∀ σ o σ', X St M ds F σ (.st a) o σ' → X St M ds F σ (.st a') o σ')
    (hb : ∀ σ o σ', X St M ds F σ (.st b) o σ' → X St M ds F σ (.st b') o σ')
    {σ σ' : Store St} {o : Res St.Val} :
    X St M ds F σ (.st (.seq a b)) o σ' → X St M ds F σ (.st (.seq a' b')) o σ' := by
  intro r; cases r with
  | seq_fell r1 r2 => exact .seq_fell (ha _ _ _ r1) (hb _ _ _ r2)
  | seq_ret r1 => exact .seq_ret (ha _ _ _ r1)

theorem decl_mono {n : Nat} {t : Tree S n} {s s' : Stmt S (n + 1)}
    (h : ∀ (F : Frame (n + 1)) σ o σ', X St M ds F σ (.st s) o σ' → X St M ds F σ (.st s') o σ')
    {F : Frame n} {σ σ' : Store St} {o : Res St.Val} :
    X St M ds F σ (.st (.decl t s)) o σ' → X St M ds F σ (.st (.decl t s')) o σ' := by
  intro r; cases r with
  | decl rt rs => exact .decl rt (h _ _ _ _ rs)

/-- A loop whose body runs as another body runs as the loop of that body. -/
theorem loop_mono {n : Nat} {F : Frame n} {σ σ' : Store St} {k : Code S n} {o : Res St.Val}
    (r : X St M ds F σ k o σ') : ∀ (c : Tree S n) (s s' : Stmt S n), k = .st (.loop c s) →
      (∀ σ o σ', X St M ds F σ (.st s) o σ' → X St M ds F σ (.st s') o σ') →
      X St M ds F σ (.st (.loop c s')) o σ' := by
  induction r with
  | loop_f rc hf => intro _ _ _ e _; cases e; exact .loop_f rc hf
  | loop_t rc ht rb _ _ _ ihl => intro _ _ _ e h; cases e; exact .loop_t rc ht (h _ _ _ rb) (ihl _ _ _ rfl h)
  | loop_ret rc ht rb => intro _ _ _ e h; cases e; exact .loop_ret rc ht (h _ _ _ rb)
  | _ => intro _ _ _ e; cases e

/-- **Rewriting the admitted `if`s keeps every run**: the same outcome and the
same store, from every frame and store, also under a sequence, a declaration
and the body of a loop. -/
theorem desug_iff {n : Nat} {s : Stmt S n} (ha : Adm s) :
    ∀ (F : Frame n) (σ : Store St) o σ', X St M ds F σ (.st (desug s)) o σ' ↔ X St M ds F σ (.st s) o σ' := by
  induction ha with
  | ret => intros; exact Iff.rfl
  | skip => intros; exact Iff.rfl
  | assign => intros; exact Iff.rfl
  | decl t _ ih =>
    intro F σ o σ'
    exact ⟨decl_mono (fun F σ o σ' => (ih F σ o σ').mp), decl_mono (fun F σ o σ' => (ih F σ o σ').mpr)⟩
  | seq _ _ iha ihb =>
    intro F σ o σ'
    exact ⟨seq_mono (fun σ o σ' => (iha F σ o σ').mp) (fun σ o σ' => (ihb F σ o σ').mp),
      seq_mono (fun σ o σ' => (iha F σ o σ').mpr) (fun σ o σ' => (ihb F σ o σ').mpr)⟩
  | loop c _ ih =>
    intro F σ o σ'
    exact ⟨fun r => loop_mono r _ _ _ rfl (fun σ o σ' => (ih F σ o σ').mp),
      fun r => loop_mono r _ _ _ rfl (fun σ o σ' => (ih F σ o σ').mpr)⟩
  | iteR => intros; exact ite_ret.symm
  | iteA c i a b => intros; simp only [desug, ite_true]; exact ite_assign.symm

end Sugar

/-! ## B. Guards through the conditional -/

section Guards

open Jlt.Typed (Good Sem CallSem FormTot)

/-- What the guard rule reads, and what it needs to be sound.  `isEq c e`: the
tree `c` is the test that `e` equals zero; `isNe c e`, that it does not.
`div φ`: the place of the divisor of a partial form, `none` for a total one.
`nz`: a value that is not zero.  The semantic facts: a zero test that is false
leaves its operand non-zero, and a non-zero test that is true does
([expr.eq]/6); a total form has a value of its type at all parts of its types; a
partial form has one where its divisor is not zero ([expr.mul]/4). -/
structure Guard (Y : Types.TypeSystem St) where
  isEq : {p : Nat} → Tree S p → Tree S p → Prop
  isNe : {p : Nat} → Tree S p → Tree S p → Prop
  nz : St.Val → Prop
  div : (φ : S.Form) → Option (Fin (S.arity φ))
  eq_false : ∀ {M : Modes} {ds : List (Fn S)} {n : Nat} {F : Frame n} {σ σ' : Store St} {c e : Tree S n}
    {w : St.Val}, isEq c e → X St M ds F σ (.ex c) (.val w) σ' → St.truth w = some false →
    ∃ u, X St M ds F σ (.ex e) (.val u) σ ∧ nz u
  ne_true : ∀ {M : Modes} {ds : List (Fn S)} {n : Nat} {F : Frame n} {σ σ' : Store St} {c e : Tree S n}
    {w : St.Val}, isNe c e → X St M ds F σ (.ex c) (.val w) σ' → St.truth w = some true →
    ∃ u, X St M ds F σ (.ex e) (.val u) σ ∧ nz u
  total : ∀ φ, div φ = none → FormTot Y φ
  part : ∀ φ i, div φ = some i → ∀ as b, Y.form φ as b → ∀ vs, (∀ j, Y.mem (as j) (vs j)) →
    nz (vs i) → ∃ v, St.op φ vs = some v ∧ Y.mem b v

variable {Y : Types.TypeSystem St}

/-- **The guard rule.**  `GTy G Cl L t`: in `t`, a partial form occurs only where
its divisor, the same tree written the same way, is in `L`, the trees known to
be non-zero.  `c ? a : b` with `c` the test `e == 0` adds `e` in `b`; with `c`
the test `e != 0`, in `a` ([expr.cond]/1).  Calls are of definitions in `Cl`.
Under Rule 1 a tree has no effect, so comparing the trees is enough; the rule is
syntactic, and a divisor that is non-zero for a deeper reason still needs the
test written.  No rule for fields, uses or loops: they are outside this layer. -/
inductive GTy (G : Guard Y) (Cl : Nat → Nat → Prop) : {p : Nat} → List (Tree S p) → Tree S p → Prop where
  | param {p : Nat} {L : List (Tree S p)} (i : Fin p) : GTy G Cl L (.param i)
  | form {p : Nat} {L : List (Tree S p)} {φ : S.Form} {args : Fin (S.arity φ) → Tree S p} :
      (∀ i, G.div φ = some i → args i ∈ L) → (∀ j, GTy G Cl L (args j)) → GTy G Cl L (.form φ args)
  | call {p : Nat} {L : List (Tree S p)} {f k : Nat} {args : Fin k → Tree S p} :
      Cl f k → (∀ j, GTy G Cl L (args j)) → GTy G Cl L (.call f k args)
  | cond {p : Nat} {L : List (Tree S p)} {c a b : Tree S p} :
      GTy G Cl L c → GTy G Cl L a → GTy G Cl L b → GTy G Cl L (.cond c a b)
  | condEq {p : Nat} {L : List (Tree S p)} {c e a b : Tree S p} : G.isEq c e →
      GTy G Cl L c → GTy G Cl L a → GTy G Cl (e :: L) b → GTy G Cl L (.cond c a b)
  | condNe {p : Nat} {L : List (Tree S p)} {c e a b : Tree S p} : G.isNe c e →
      GTy G Cl L c → GTy G Cl (e :: L) a → GTy G Cl L b → GTy G Cl L (.cond c a b)

variable {E : Nat → Types.Scheme Y.Ty} {M : Modes} {ds : List (Fn S)}

/-- The trees of `L` run to non-zero values in this frame and store. -/
def NZ (G : Guard Y) (M : Modes) (ds : List (Fn S)) {n : Nat} (F : Frame n) (σ : Store St)
    (L : List (Tree S n)) : Prop :=
  ∀ e ∈ L, ∀ u, X St M ds F σ (.ex e) (.val u) σ → G.nz u

/-- What a true or false test adds to `L`. -/
theorem nz_cons {G : Guard Y} {n : Nat} {F : Frame n} {σ : Store St} {L : List (Tree S n)} {e : Tree S n}
    (hL : NZ G M ds F σ L) (he : ∃ u, X St M ds F σ (.ex e) (.val u) σ ∧ G.nz u) : NZ G M ds F σ (e :: L) := by
  intro e' h' u ru
  rcases List.mem_cons.mp h' with rfl | h'
  · obtain ⟨u₀, ru₀, hz⟩ := he; cases Res.val.inj (det ru ru₀).1; exact hz
  · exact hL e' h' u ru

/-- **Soundness of the guard rule.**  A tree that the rule accepts and that is
typed runs, from every store whose objects hold values of their types and in
which the trees of `L` are non-zero, to a value of its type, and leaves the
store. -/
theorem gty_sound (G : Guard Y) {Cl : Nat → Nat → Prop} (hCl : ∀ f k, Cl f k → CallSem Y E M ds f k)
    (N : Types.Names Y.Ty) {p : Nat} {L : List (Tree S p)} {t : Tree S p} (hg : GTy G Cl L t) :
    ∀ Γ τ, Types.HasTy Y E N Γ t τ → ∀ (F : Frame p) (σ : Store St), Good Y Γ F σ → NZ G M ds F σ L →
      ∃ v, X St M ds F σ (.ex t) (.val v) σ ∧ Y.mem τ v := by
  induction hg with
  | param i =>
    intro Γ τ ht F σ hG _; cases ht
    obtain ⟨v, hv, hm⟩ := hG i; exact ⟨v, .read i hv, hm⟩
  | @form L φ args hd _ ih =>
    intro Γ τ ht F σ hG hL
    cases ht with
    | form hf hargs =>
      have hv := fun j => ih j Γ _ (hargs j) F σ hG hL
      have hm := fun j => (Classical.choose_spec (hv j)).2
      have hr := fun j => (Classical.choose_spec (hv j)).1
      have hop : ∃ v, St.op φ (fun j => Classical.choose (hv j)) = some v ∧ Y.mem τ v := by
        cases h : G.div φ with
        | none => exact G.total φ h _ _ hf _ hm
        | some i => exact G.part φ i h _ _ hf _ hm (hL _ (hd i h) _ (hr i))
      obtain ⟨v, hop, hmv⟩ := hop
      exact ⟨v, .form (fun _ => σ) rfl hr hop, hmv⟩
  | call hc _ ih =>
    intro Γ τ ht F σ hG hL
    cases ht with
    | call c hargs =>
      have hv := fun j => ih j Γ _ (hargs j) F σ hG hL
      exact hCl _ _ hc c F σ _ (fun j => Classical.choose (hv j))
        (fun j => (Classical.choose_spec (hv j)).1) (fun j => (Classical.choose_spec (hv j)).2)
  | cond _ _ _ ihc iha ihb =>
    intro Γ τ ht F σ hG hL
    cases ht with
    | cond htc hta htb =>
      obtain ⟨w, rc, hw⟩ := ihc Γ _ htc F σ hG hL
      obtain ⟨bv, ht⟩ := Y.truth_some w hw
      cases bv with
      | true => obtain ⟨v, r, hm⟩ := iha Γ τ hta F σ hG hL; exact ⟨v, .cond_t rc ht r, hm⟩
      | false => obtain ⟨v, r, hm⟩ := ihb Γ τ htb F σ hG hL; exact ⟨v, .cond_f rc ht r, hm⟩
  | condEq hq _ _ _ ihc iha ihb =>
    intro Γ τ ht F σ hG hL
    cases ht with
    | cond htc hta htb =>
      obtain ⟨w, rc, hw⟩ := ihc Γ _ htc F σ hG hL
      obtain ⟨bv, ht⟩ := Y.truth_some w hw
      cases bv with
      | true => obtain ⟨v, r, hm⟩ := iha Γ τ hta F σ hG hL; exact ⟨v, .cond_t rc ht r, hm⟩
      | false =>
        obtain ⟨v, r, hm⟩ := ihb Γ τ htb F σ hG (nz_cons hL (G.eq_false hq rc ht))
        exact ⟨v, .cond_f rc ht r, hm⟩
  | condNe hq _ _ _ ihc iha ihb =>
    intro Γ τ ht F σ hG hL
    cases ht with
    | cond htc hta htb =>
      obtain ⟨w, rc, hw⟩ := ihc Γ _ htc F σ hG hL
      obtain ⟨bv, ht⟩ := Y.truth_some w hw
      cases bv with
      | true =>
        obtain ⟨v, r, hm⟩ := iha Γ τ hta F σ hG (nz_cons hL (G.ne_true hq rc ht))
        exact ⟨v, .cond_t rc ht r, hm⟩
      | false => obtain ⟨v, r, hm⟩ := ihb Γ τ htb F σ hG hL; exact ⟨v, .cond_f rc ht r, hm⟩

/-- **The guard rule discharges `Sem`**: a tree accepted with nothing known and
typed is in the judgement `Typed.Sem` that `Typed.st_total` asks of the trees of
a body.  Totality is a matter of typing, not of evaluating. -/
theorem gty_sem (G : Guard Y) {Cl : Nat → Nat → Prop} (hCl : ∀ f k, Cl f k → CallSem Y E M ds f k)
    (N : Types.Names Y.Ty) {p : Nat} {Γ : Fin p → Y.Ty} {t : Tree S p} {τ : Y.Ty}
    (hg : GTy G Cl [] t) (ht : Types.HasTy Y E N Γ t τ) : Sem Y M ds p Γ t τ :=
  fun F σ hG => gty_sound G hCl N hg Γ τ ht F σ hG (fun _ h => by cases h)

end Guards

/-! ### Listing 3's `Euclid`, total by typing -/

section Euclid

open Jlt.Record (Form Val encP euclidBody ueqT umodT ulitT getT aggT)
open Jlt.Typed (Good Sem CallSem FormTot)

/-- Types for `Euclid`'s call operator: the class `Euclid`, `Pair`, `unsigned`,
truth values and `size_t`. -/
inductive UTy where
  | euclid | pair | uint | truth | size

def memU : UTy → Val → Prop
  | .euclid, v => v = .tuple []
  | .pair, v => ∃ p, v = encP p
  | .uint, v => ∃ x, v = .uint x
  | .truth, v => ∃ b, v = .truth b
  | .size, v => ∃ a, v = .size a

/-- The forms of the body: literals, `==` and `%` at `unsigned`, `Pair{a, b}`,
and the reads of `a` and `b`. -/
def formU : (φ : Form) → (Fin (Record.sig.arity φ) → UTy) → UTy → Prop
  | .ulit _, _, b => b = .uint
  | .ueq, as, b => as ⟨0, by decide⟩ = .uint ∧ as ⟨1, by decide⟩ = .uint ∧ b = .truth
  | .umod, as, b => as ⟨0, by decide⟩ = .uint ∧ as ⟨1, by decide⟩ = .uint ∧ b = .uint
  | .agg k, as, b => k = 2 ∧ (∀ j, as j = .uint) ∧ b = .pair
  | .get i, as, b => i < 2 ∧ as ⟨0, Nat.one_pos⟩ = .pair ∧ b = .uint
  | _, _, _ => False

def tyU : Types.TypeSystem Record.St where
  Ty := UTy
  mem := memU
  form := formU
  truth := .truth
  count := .size
  truth_some v h := by obtain ⟨b, rfl⟩ := h; exact ⟨b, rfl⟩
  count_some v h := by obtain ⟨a, rfl⟩ := h; exact ⟨_, rfl⟩
  index_mem _ _ _ _ _ _ := ⟨_, rfl⟩

/-- `%` is the one partial form; its divisor is the second operand. -/
def divU : (φ : Form) → Option (Fin (Record.sig.arity φ))
  | .umod => some ⟨1, by decide⟩
  | _ => none

theorem totalU (φ : Form) (h : divU φ = none) : FormTot tyU φ := by
  intro as b hf vs hvs
  change formU φ as b at hf
  cases φ with
  | ulit a => change b = .uint at hf; subst hf; exact ⟨_, rfl, a, rfl⟩
  | ueq =>
    obtain ⟨h0, h1, rfl⟩ := hf
    obtain ⟨x, hx⟩ : memU .uint (vs ⟨0, by decide⟩) := h0 ▸ hvs _
    obtain ⟨y, hy⟩ : memU .uint (vs ⟨1, by decide⟩) := h1 ▸ hvs _
    exact ⟨.truth (decide (x = y)), by simp only [Record.St, hx, hy], _, rfl⟩
  | umod => cases h
  | agg k =>
    obtain ⟨rfl, ha, rfl⟩ := hf
    obtain ⟨x, hx⟩ : memU .uint (vs ⟨0, by decide⟩) := ha _ ▸ hvs _
    obtain ⟨y, hy⟩ : memU .uint (vs ⟨1, by decide⟩) := ha _ ▸ hvs _
    refine ⟨_, rfl, ⟨UInt32.ofBitVec x, UInt32.ofBitVec y⟩, ?_⟩
    have e : ∀ w : Fin 2 → Val, List.ofFn w = [w ⟨0, by decide⟩, w ⟨1, by decide⟩] := fun w => by
      rw [List.ofFn_succ, List.ofFn_succ, List.ofFn_zero]; rfl
    refine (congrArg Val.tuple (e vs)).trans ?_
    show Val.tuple [vs ⟨0, by decide⟩, vs ⟨1, by decide⟩] = _
    rw [hx, hy]; rfl
  | get i =>
    obtain ⟨hi, h0, rfl⟩ := hf
    obtain ⟨p, hp⟩ : memU .pair (vs ⟨0, Nat.one_pos⟩) := h0 ▸ hvs _
    rcases (by omega : i = 0 ∨ i = 1) with rfl | rfl
    · exact ⟨_, by simp only [Record.St, hp, encP]; rfl, _, rfl⟩
    · exact ⟨_, by simp only [Record.St, hp, encP]; rfl, _, rfl⟩
  | _ => exact hf.elim

theorem partU (φ : Form) (i : Fin (Record.sig.arity φ)) (h : divU φ = some i) (as : Fin (Record.sig.arity φ) → UTy)
    (b : UTy) (hf : formU φ as b) (vs : Fin (Record.sig.arity φ) → Val) (hvs : ∀ j, memU (as j) (vs j))
    (hz : vs i ≠ .uint 0) : ∃ v, Record.St.op φ vs = some v ∧ memU b v := by
  cases φ <;> simp only [divU, reduceCtorEq] at h
  cases h
  obtain ⟨h0, h1, rfl⟩ := hf
  obtain ⟨x, hx⟩ : memU .uint (vs ⟨0, by decide⟩) := h0 ▸ hvs _
  obtain ⟨y, hy⟩ : memU .uint (vs ⟨1, by decide⟩) := h1 ▸ hvs _
  have hy0 : y ≠ 0 := fun e => hz (by rw [hy, e])
  exact ⟨.uint (x % y), by simp only [Record.St, hx, hy, hy0, ite_false], _, rfl⟩

/-- The zero test of Listing 3, `e == 0u`, false: `e` is not zero. -/
theorem eqU_false {M : Modes} {ds : List (Fn Record.sig)} {n : Nat} {F : Frame n} {σ σ' : Store Record.St}
    {c e : Tree Record.sig n} {w : Val} (hc : c = ueqT e (ulitT 0))
    (r : X Record.St M ds F σ (.ex c) (.val w) σ') (hf : Record.St.truth w = some false) :
    ∃ u, X Record.St M ds F σ (.ex e) (.val u) σ ∧ u ≠ .uint 0 := by
  subst hc
  cases r with
  | @form _ _ _ _ _ vs _ σs h0 hargs hop =>
    have hc := Machine.chain_const σs (fun j => keeps (hargs j))
    have hσ : ∀ j, σs j = σ := fun j => (hc j).trans h0
    have r0 := hargs ⟨0, by decide⟩
    have r1 := hargs ⟨1, by decide⟩
    simp only [hσ, two, ite_true, Nat.one_ne_zero, ite_false] at r0 r1
    have e1 : _ = Val.uint 0 := (det r1 (.form (vs := fun j => Fin.elim0 j) (fun _ => σ) rfl
      (fun j => Fin.elim0 j) rfl)).1 |> Res.val.inj
    refine ⟨_, r0, fun e0 => ?_⟩
    simp only [Record.St, e0, e1] at hop
    cases hop; cases hf

/-- The guards of Listing 3: the zero test `e == 0u`, no `!=`, `%` partial in
its second operand.  The signature of `Jlt.Record` has no `!=`. -/
def GU : Guard tyU where
  isEq c e := c = ueqT e (ulitT 0)
  isNe _ _ := False
  nz u := u ≠ .uint 0
  div := divU
  eq_false h r hf := eqU_false h r hf
  ne_true h := h.elim
  total := totalU
  part := partU

theorem gty_two {Cl : Nat → Nat → Prop} {p q : Nat} {L : List (Tree Record.sig p)} {a b : Tree Record.sig p}
    (ha : GTy GU Cl L a) (hb : GTy GU Cl L b) : ∀ j : Fin q, GTy GU Cl L (two a b j) := by
  intro j; unfold two; split
  · exact ha
  · exact hb

theorem gty_get {Cl : Nat → Nat → Prop} {p : Nat} {L : List (Tree Record.sig p)} (i : Nat) (k : Fin p) :
    GTy GU Cl L (getT i (.param k)) :=
  .form (fun _ h => by cases h) (fun _ => .param k)

theorem gty_lit {Cl : Nat → Nat → Prop} {p : Nat} {L : List (Tree Record.sig p)} (a : BitVec 32) :
    GTy GU Cl L (ulitT a) :=
  .form (fun _ h => by cases h) (fun j => j.elim0)

/-- **Listing 3's body passes the guard rule**: `p.a % p.b` stands in the branch
of `p.b == 0u ? 0u : p.a % p.b` where the test `p.b == 0u` is false. -/
theorem euclid_gty : GTy GU (fun _ _ => False) [] euclidBody := by
  have hq : GTy GU (fun _ _ => False) [] (ueqT (getT 1 (.param 1)) (ulitT 0)) :=
    .form (fun _ h => by cases h) (gty_two (gty_get (p := 2) 1 1) (gty_lit 0))
  refine .form (fun _ h => by cases h) (gty_two (.cond hq (gty_get (p := 2) 0 1) (gty_get 1 1))
    (.condEq (e := getT 1 (.param 1)) rfl hq (gty_lit 0) ?_))
  refine .form (fun i h => ?_) (gty_two (gty_get (p := 2) 0 1) (gty_get 1 1))
  cases h; simp [two]

/-- **A bare `a % b` is refused**: with nothing known, `%` has no guard. -/
theorem mod_bare {Cl : Nat → Nat → Prop} {p : Nat} (a b : Tree Record.sig p) :
    ¬ GTy GU Cl [] (umodT a b) := by
  intro h
  cases h with
  | form hd _ => exact List.not_mem_nil (hd ⟨1, by decide⟩ rfl)

/-- No calls in the body; the scheme is never read. -/
def EU : Nat → Types.Scheme UTy := fun _ => ⟨Unit, fun _ _ => .uint, fun _ => .uint,
  fun _ => ⟨fun _ _ _ => .uint, fun _ _ => .uint⟩⟩

/-- The parameters of `Euclid::operator()(Pair p) const`: the object, `p`. -/
def ΓE : Fin 2 → UTy := two .euclid .pair

theorem euclid_ty (N : Types.Names UTy) : Types.HasTy tyU EU N ΓE euclidBody UTy.pair := by
  have hg : ∀ i, i < 2 → Types.HasTy tyU EU N ΓE (getT i (.param 1)) UTy.uint := fun i hi =>
    .form (as := fun _ => UTy.pair) ⟨hi, rfl, rfl⟩ (fun _ => .param 1)
  have hl : Types.HasTy tyU EU N ΓE (ulitT 0) UTy.uint := .form (as := fun j => j.elim0) rfl (fun j => j.elim0)
  have hq : Types.HasTy tyU EU N ΓE (ueqT (getT 1 (.param 1)) (ulitT 0)) UTy.truth :=
    .form (as := fun _ => UTy.uint) ⟨rfl, rfl, rfl⟩ (fun j => by unfold two; split; exact hg 1 (by decide); exact hl)
  have hm : Types.HasTy tyU EU N ΓE (umodT (getT 0 (.param 1)) (getT 1 (.param 1))) UTy.uint :=
    .form (as := fun _ => UTy.uint) ⟨rfl, rfl, rfl⟩
      (fun j => by unfold two; split; exact hg 0 (by decide); exact hg 1 (by decide))
  refine .form (as := fun _ => UTy.uint) ⟨rfl, fun _ => rfl, rfl⟩ (fun j => ?_)
  unfold two; split
  · exact .cond hq (hg 0 (by decide)) (hg 1 (by decide))
  · exact .cond hq hl hm

/-- `Euclid`'s body runs to a `Pair` from every store where `p` holds a `Pair`,
by the guard rule and typing. -/
theorem euclid_total (M : Modes) (ds : List (Fn Record.sig)) : Sem tyU M ds 2 ΓE euclidBody UTy.pair :=
  gty_sem GU (E := EU) (fun _ _ h => h.elim) ⟨fun _ _ _ => .uint, fun _ _ => .uint⟩ euclid_gty
    (euclid_ty _)

/-- **`Typed.euclid_sem` from typing**: `Euclid{}`'s call operator keeps its
types, a `Pair` to a `Pair`, with the body's totality from `euclid_total` and
not from `Record.euclid_ev`. -/
theorem euclid_callSem : CallSem Typed.tys Typed.E Record.modes Record.ds 0 2 := by
  intro _ n F σ args vs ra hm
  have hH := Generic.callee_holds (M := Record.modes) (ds := Record.ds) 0 ra
    (rfl : (lift Record.euclidD).params = 2)
  have hG : Good tyU ΓE (callee Record.modes 0 F args vs σ (rfl : (lift Record.euclidD).params = 2))
      (Machine.alloc (Machine.bindings Record.modes 0 F.loc args) vs σ).1 := by
    intro ⟨i, hi⟩
    refine ⟨_, hH ⟨i, hi⟩, ?_⟩
    rcases (by omega : i = 0 ∨ i = 1) with rfl | rfl
    · exact hm ⟨0, hi⟩
    · exact hm ⟨1, hi⟩
  obtain ⟨v, rb, hv⟩ := euclid_total Record.modes Record.ds _ _ hG
  have r := X.call (f := 0) (D := lift Record.euclidD) (fun _ => σ) rfl ra rfl rfl (.ret rb)
  rw [call_store r] at r
  exact ⟨v, r, hv⟩

end Euclid

end Jlt.Shape
