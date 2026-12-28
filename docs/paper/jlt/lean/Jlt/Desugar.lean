import Jlt.Types

/-!
# Sugar: Proposition Fixed point, Proposition Chain and Theorem Adequacy on Jlt

The paper's Definition Desugar is macro elimination in the sense of
M. Felleisen, "On the expressive power of programming languages", Science of
Computer Programming 17 (1991), Definitions 3.3 and 3.11, with the kernel as the
smaller language.  Its conditions on the map are here: E1, that no sugar is
left, is `desugar_clean`; E2, that the kernel is left as it is, holds of `read`
by its definition, at a form that is not the reading's; E4, that a construct is
replaced by a term over the smaller language at the translations of its parts,
is the definition of `read`.  Its condition on evaluation, E3, follows from
`desugar_eval`, which is stronger: every tree keeps its value.

`Steps`: one step of a rewriting, kept abstract, as an earlier draft of the
paper defined `desugar`.  A step removes one form with a reading and adds forms
only at places earlier on the list.  Then iterating it ends, at one fixed point
(`fixed_point`), and the iteration is the identity on programs without sugar and
idempotent (`fix_kernel`, `fix_idem`).  The paper no longer cites these.

`Reading`: a form and the tree it is read as, a tree over the form's value
parts.  `read` puts the reading in for the form wherever it occurs, in
definitions, required expressions and the test.  `read_eval`: where the reading
gives the value of its form at all values of its parts, every tree keeps its
value.  So adequacy of a reading, which the paper states of every test of a
program, follows from a statement about the reading alone.  `desugar` reads
the forms of a list, the last on the paper's list first, and no form of the
list is left (`desugar_clean`), which is the paper's Proposition Fixed point.
`desugarProg_local` is the first half of Proposition Local.  `adequacy_sugar` is
Theorem Adequacy on Jlt.

Differences from the paper.
- `desugar` replaces all occurrences of a form at once, the last reading on the
  paper's list first, as Definition Desugar does.  A form here has no condition,
  and a reading does not depend on the declarations in scope.
- Condition (c), that a reading changes the image of the type of no declaration,
  holds here by construction: `readDefn` keeps the parameters of a definition.
- A reading is of a form whose parts are all evaluated, and it is a fixed tree
  over them.  So the readings that bind a variable or add a definition, as those
  of an assignment, a loop with any body and a lambda, and the `if` statement with
  a guarded branch, are not covered.  A function that a reading needs, as the step
  of a loop, is a definition of the program from the start.
- `AdequateReading` speaks of the reading alone; the paper's condition, that no
  test of a program changes its value, follows from it (`desugar_eval`).
- `SamePick` assumes that overload resolution finds the same definitions after a
  reading: the paper's condition (e), without its case of a restriction of the
  same definition.  Conditions (d) and (f) are not modelled.
  `adequacy_sugar` takes as a hypothesis what (f) gives, that the test has a value.
-/

set_option autoImplicit false

namespace Jlt.Desugar
open Jlt.Templates Jlt.Types

/-! ## Iterated, `desugar` ends at one fixed point -/

/-- `c'` comes from `c` by a smaller number at some place below `n` and the same
numbers at all later places. -/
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

/-- A step of `desugar`: a function, as the form it replaces is determined, or
`none` where no reading applies; the number of forms at each place on the list
of `n` readings; and what (a) and (b) give, that a step removes a form at some
place and changes the numbers only at earlier ones. -/
structure Steps (P : Type) where
  step : P → Option P
  n : Nat
  count : P → Nat → Nat
  less : ∀ p q, step p = some q → Less n (count q) (count p)

variable {P : Type}

/-- `q` is reached from `p` by steps. -/
inductive Steps.Reach (D : Steps P) : P → P → Prop where
  | refl (p : P) : D.Reach p p
  | head {p q r : P} : D.step p = some q → D.Reach q r → D.Reach p r

/-- A rewriting whose steps lower the numbers ends, at one fixed point.  The
paper's Proposition Fixed point is `desugar_clean`. -/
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

/-- The fixed point of a program. -/
noncomputable def Steps.fix (D : Steps P) (p : P) : P := Classical.choose (D.fixed_point p)

theorem Steps.fix_spec (D : Steps P) (p : P) : D.Reach p (D.fix p) ∧ D.step (D.fix p) = none :=
  ⟨(Classical.choose_spec (D.fixed_point p)).1, (Classical.choose_spec (D.fixed_point p)).2.1⟩

/-- **Proposition Chain (a).**  A program to which no reading applies, as one of
the kernel, is its own fixed point. -/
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

/-! ## A reading, and the trees it is put into -/

variable {S : Sig} {St : Std S}

/-- A form and what it is read as: a tree over the form's value parts, which
calls no field of a record. -/
structure Reading (S : Sig) where
  form : S.Form
  tree : Tree S (S.arity form)
  plain : ∀ r m, ¬ tree.Uses r m

variable [DecidableEq S.Form]

/-- The reading put in for its form, wherever it occurs, the parts of a node
before the node.  At a form of the reading it is Felleisen's E4, at every other
form his E2. -/
def read (R : Reading S) : {p : Nat} → Tree S p → Tree S p
  | _, .param i => .param i
  | _, .call f k args => .call f k (fun j => read R (args j))
  | _, .form φ args =>
      if h : φ = R.form then
        Tree.subst (fun j => read R (args (Fin.cast (by rw [h]) j))) R.tree
      else .form φ (fun j => read R (args j))
  | _, .field r k args => .field r k (fun j => read R (args j))
  | _, .use f k fs args => .use f k (fun r m => read R (fs r m)) (fun j => read R (args j))
  | _, .cond c a b => .cond (read R c) (read R a) (read R b)
  | _, .loop f k gs n z cs =>
      .loop f k (fun r m => read R (gs r m)) (read R n) (read R z) (fun j => read R (cs j))

def readDefn (R : Reading S) (d : Defn S) : Defn S := { params := d.params, body := read R d.body }

omit [DecidableEq S.Form] in
theorem subst_subst {p q r : Nat} (τ : Fin p → Tree S q) (σ : Fin q → Tree S r) (t : Tree S p) :
    Tree.subst σ (Tree.subst τ t) = Tree.subst (fun i => Tree.subst σ (τ i)) t := by
  induction t with
  | param i => rfl
  | call f k args ih => simp only [Tree.subst, ih]
  | form φ args ih => simp only [Tree.subst, ih]
  | field r k args ih => simp only [Tree.subst, ih]
  | use f k fs args _ ih => simp only [Tree.subst, ih]
  | cond c a b ihc iha ihb => simp only [Tree.subst, ihc, iha, ihb]
  | loop f k gs n z cs _ ihn ihz ihc => simp only [Tree.subst, ihn, ihz, ihc]

omit [DecidableEq S.Form] in
theorem inst_subst (fs : Nat → (m : Nat) → Tree S m) {p q : Nat} (τ : Fin p → Tree S q)
    (t : Tree S p) :
    Tree.inst fs (Tree.subst τ t) = Tree.subst (fun i => Tree.inst fs (τ i)) (Tree.inst fs t) := by
  induction t with
  | param i => rfl
  | call f k args ih => simp only [Tree.subst, Tree.inst, ih]
  | form φ args ih => simp only [Tree.subst, Tree.inst, ih]
  | field r k args ih => simp only [Tree.subst, Tree.inst, ih, subst_subst]
  | use f k gs args _ ih => simp only [Tree.subst, Tree.inst, ih]
  | cond c a b ihc iha ihb => simp only [Tree.subst, Tree.inst, ihc, iha, ihb]
  | loop f k gs n z cs _ ihn ihz ihc => simp only [Tree.subst, Tree.inst, ihn, ihz, ihc]

theorem read_subst (R : Reading S) {p q : Nat} (τ : Fin p → Tree S q) (t : Tree S p) :
    read R (Tree.subst τ t) = Tree.subst (fun i => read R (τ i)) (read R t) := by
  induction t with
  | param i => rfl
  | call f k args ih => simp only [Tree.subst, read, ih]
  | form φ args ih =>
    simp only [Tree.subst, read]
    split
    · simp only [subst_subst, ih]
    · simp only [Tree.subst, ih]
  | field r k args ih => simp only [Tree.subst, read, ih]
  | use f k fs args _ ih => simp only [Tree.subst, read, ih]
  | cond c a b ihc iha ihb => simp only [Tree.subst, read, ihc, iha, ihb]
  | loop f k gs n z cs _ ihn ihz ihc => simp only [Tree.subst, read, ihn, ihz, ihc]

/-- Reading and instantiating change places: a template may be desugared before
its use is known. -/
theorem read_inst (R : Reading S) (fs : Nat → (m : Nat) → Tree S m) {p : Nat} (t : Tree S p) :
    read R (Tree.inst fs t) = Tree.inst (fun r m => read R (fs r m)) (read R t) := by
  induction t with
  | param i => rfl
  | call f k args ih => simp only [Tree.inst, read, ih]
  | form φ args ih =>
    simp only [Tree.inst, read]
    split
    · simp only [inst_subst, inst_of_noUse _ R.tree R.plain, ih]
    · simp only [Tree.inst, ih]
  | field r k args ih => simp only [Tree.inst, read, read_subst, ih]
  | use f k gs args ihg ih => simp only [Tree.inst, read, ihg, ih]
  | cond c a b ihc iha ihb => simp only [Tree.inst, read, ihc, iha, ihb]
  | loop f k gs n z cs ihg ihn ihz ihc => simp only [Tree.inst, read, ihg, ihn, ihz, ihc]

/-- **A reading is adequate** in the program `ds` when it has, at all values of
its form's parts, the value that the standard gives the form. -/
def AdequateReading (St : Std S) (pk : Pick S) (ds : List (Defn S)) (R : Reading S) : Prop :=
  ∀ vs v, St.op R.form vs = some v → Eval St pk ds vs R.tree v

/-- The compiler's choices on the program as read: the same ones. -/
def SamePick (R : Reading S) (pk pk' : Pick S) : Prop :=
  ∀ f fs, pk' f (fun r m => read R (fs r m)) = ((pk f fs).1, fun r m => read R ((pk f fs).2 r m))

/-- **A reading that agrees with its form changes the value of no tree**, in
definitions, required expressions and tests alike. -/
theorem read_eval (R : Reading S) (pk pk' : Pick S) (hp : SamePick R pk pk') (ds : List (Defn S))
    (A : AdequateReading St pk' (ds.map (readDefn R)) R) {p : Nat} {η : Fin p → St.Val}
    {t : Tree S p} {v : St.Val} (e : Eval St pk ds η t v) :
    Eval St pk' (ds.map (readDefn R)) η (read R t) v := by
  have get : ∀ (f : Nat) (d : Defn S), ds[f]? = some d → (ds.map (readDefn R))[f]? = some (readDefn R d) := by
    intro f d h; rw [List.getElem?_map, h]; rfl
  induction e with
  | param i => exact .param i
  | @form p η φ args vs v _ hop ih =>
    simp only [read]
    split
    · next h =>
      subst h
      exact eval_subst (A vs v hop) _ (fun j => ih j)
    · exact .form ih hop
  | call _ hd h _ iha ihb => exact .call iha (get _ _ hd) h ihb
  | @use p η f k fs args vs d v _ hd h _ iha ihb =>
    have e1 : (pk' f (fun r m => read R (fs r m))).1 = (pk f fs).1 := by rw [hp]
    have e2 : (pk' f (fun r m => read R (fs r m))).2 = fun r m => read R ((pk f fs).2 r m) := by
      rw [hp]
    refine .use iha (d := readDefn R d) (by rw [e1]; exact get _ _ hd) h ?_
    rw [e2]
    show Eval St pk' _ _ (Tree.inst _ (read R d.body)) _
    rw [← read_inst]
    exact ihb
  | cond_t _ ht _ ihc iha => exact .cond_t ihc ht iha
  | cond_f _ hf _ ihc ihb => exact .cond_f ihc hf ihb
  | @loop p η f k gs n z cs c v₀ m ws d vs _ hm _ _ hd h h0 _ ihn ihz ihc ihs =>
    refine .loop (gs := fun r m => read R (gs r m)) (d := readDefn R d) ihn hm ihz ihc (get _ _ hd) h h0
      (fun i hi => ?_)
    show Eval St pk' _ _ (Tree.inst _ (read R d.body)) _
    rw [← read_inst]
    exact ihs i hi

/-! ## A list of readings -/

/-- The form `φ` occurs nowhere in the tree, in required expressions neither. -/
def Without (φ : S.Form) : {p : Nat} → Tree S p → Prop
  | _, .param _ => True
  | _, .call _ _ args => ∀ j, Without φ (args j)
  | _, .form ψ args => ψ ≠ φ ∧ ∀ j, Without φ (args j)
  | _, .field _ _ args => ∀ j, Without φ (args j)
  | _, .use _ _ fs args => (∀ r m, Without φ (fs r m)) ∧ ∀ j, Without φ (args j)
  | _, .cond c a b => Without φ c ∧ Without φ a ∧ Without φ b
  | _, .loop _ _ gs n z cs =>
      (∀ r m, Without φ (gs r m)) ∧ Without φ n ∧ Without φ z ∧ ∀ j, Without φ (cs j)

omit [DecidableEq S.Form] in
theorem without_subst (φ : S.Form) {p q : Nat} (τ : Fin p → Tree S q) (t : Tree S p)
    (ht : Without φ t) (hτ : ∀ i, Without φ (τ i)) : Without φ (Tree.subst τ t) := by
  induction t with
  | param i => exact hτ i
  | call f k args ih => exact fun j => ih j τ (ht j) hτ
  | form ψ args ih => exact ⟨ht.1, fun j => ih j τ (ht.2 j) hτ⟩
  | field r k args ih => exact fun j => ih j τ (ht j) hτ
  | use f k fs args _ ih => exact ⟨ht.1, fun j => ih j τ (ht.2 j) hτ⟩
  | cond c a b ihc iha ihb => exact ⟨ihc τ ht.1 hτ, iha τ ht.2.1 hτ, ihb τ ht.2.2 hτ⟩
  | loop f k gs n z cs _ ihn ihz ihc =>
    exact ⟨ht.1, ihn τ ht.2.1 hτ, ihz τ ht.2.2.1 hτ, fun j => ihc j τ (ht.2.2.2 j) hτ⟩

/-- Reading removes its own form and brings back none that was gone. -/
theorem read_without (R : Reading S) (φ : S.Form) (hR : Without φ R.tree) {p : Nat} (t : Tree S p)
    (h : φ = R.form ∨ Without φ t) : Without φ (read R t) := by
  induction t with
  | param i => trivial
  | call f k args ih => exact fun j => ih j (h.imp id (fun h => h j))
  | form ψ args ih =>
    have ih' := fun j => ih j (h.imp id (fun h => h.2 j))
    simp only [read]
    split
    · exact without_subst φ _ _ hR (fun j => ih' _)
    · next hne => exact ⟨h.elim (fun e => e ▸ hne) (fun h => h.1), ih'⟩
  | field r k args ih => exact fun j => ih j (h.imp id (fun h => h j))
  | use f k fs args ihg ih =>
    exact ⟨fun r m => ihg r m (h.imp id (fun h => h.1 r m)), fun j => ih j (h.imp id (fun h => h.2 j))⟩
  | cond c a b ihc iha ihb =>
    exact ⟨ihc (h.imp id (fun h => h.1)), iha (h.imp id (fun h => h.2.1)),
      ihb (h.imp id (fun h => h.2.2))⟩
  | loop f k gs n z cs ihg ihn ihz ihc =>
    exact ⟨fun r m => ihg r m (h.imp id (fun h => h.1 r m)), ihn (h.imp id (fun h => h.2.1)),
      ihz (h.imp id (fun h => h.2.2.1)), fun j => ihc j (h.imp id (fun h => h.2.2.2 j))⟩

/-- `desugar` of Definition Desugar: the readings of a list, one after another,
the last on the paper's list at the head. -/
def desugar (Rs : List (Reading S)) {p : Nat} (t : Tree S p) : Tree S p :=
  Rs.foldl (fun t R => read R t) t

def desugarProg (Rs : List (Reading S)) (ds : List (Defn S)) : List (Defn S) :=
  Rs.foldl (fun ds R => ds.map (readDefn R)) ds

/-- The readings of a list at one definition. -/
def desugarDefn (Rs : List (Reading S)) (d : Defn S) : Defn S :=
  Rs.foldl (fun d R => readDefn R d) d

/-- The first half of Proposition Local, in this model: the program is read
definition by definition.  Here a reading keeps the parameters of a definition
and adds none, so this holds by construction.  The second half, that reading one
definition changes the image of no other, the paper argues from conditions (c)
and (e). -/
theorem desugarProg_local (Rs : List (Reading S)) :
    ∀ ds : List (Defn S), desugarProg Rs ds = ds.map (desugarDefn Rs) := by
  induction Rs with
  | nil =>
    intro ds
    have e : desugarDefn ([] : List (Reading S)) = id := funext fun _ => rfl
    show ds = ds.map _
    rw [e, List.map_id]
  | cons R Rs ih =>
    intro ds
    have e : desugarDefn (R :: Rs) = desugarDefn Rs ∘ readDefn R := funext fun _ => rfl
    show desugarProg Rs (ds.map (readDefn R)) = _
    rw [ih, List.map_map, e]

/-- Condition (b): a reading builds no form whose reading is its own or comes
later on the paper's list, so is done before it here. -/
def Earlier : List (Reading S) → List (Reading S) → Prop
  | _, [] => True
  | done, R :: Rs => (∀ Q ∈ R :: done, Without Q.form R.tree) ∧ Earlier (R :: done) Rs

/-- **Proposition Fixed point.**  No form of the list is left: Felleisen's E1. -/
theorem desugar_clean (Rs : List (Reading S)) : ∀ (done : List (Reading S)), Earlier done Rs →
    ∀ {p : Nat} (t : Tree S p), (∀ Q ∈ done, Without Q.form t) →
    ∀ Q, Q ∈ done ∨ Q ∈ Rs → Without Q.form (desugar Rs t) := by
  induction Rs with
  | nil => intro done _ p t ht Q hQ; exact ht Q (hQ.resolve_right (by simp))
  | cons R Rs ih =>
    intro done hE p t ht Q hQ
    refine ih (R :: done) hE.2 (read R t) ?_ Q ?_
    · intro Q hQ
      refine read_without R Q.form (hE.1 Q hQ) t ?_
      rcases List.mem_cons.mp hQ with rfl | hQ
      · exact Or.inl rfl
      · exact Or.inr (ht Q hQ)
    · rcases hQ with hQ | hQ
      · exact Or.inl (List.mem_cons_of_mem _ hQ)
      · rcases List.mem_cons.mp hQ with rfl | hQ
        · exact Or.inl List.mem_cons_self
        · exact Or.inr hQ

/-- Each reading of the list is adequate in the program that it makes.  The
compiler calls the same definitions before and after. -/
def AdequateList (St : Std S) : Pick S → List (Defn S) → List (Reading S) → Pick S → Prop
  | pk, _, [], pk' => pk' = pk
  | pk, ds, R :: Rs, pk' => ∃ pk₁, SamePick R pk pk₁ ∧
      AdequateReading St pk₁ (ds.map (readDefn R)) R ∧
      AdequateList St pk₁ (ds.map (readDefn R)) Rs pk'

/-- **`desugar` changes the value of no tree.** -/
theorem desugar_eval (Rs : List (Reading S)) : ∀ (pk pk' : Pick S) (ds : List (Defn S)),
    AdequateList St pk ds Rs pk' → ∀ {p : Nat} {η : Fin p → St.Val} {t : Tree S p} {v : St.Val},
    Eval St pk ds η t v → Eval St pk' (desugarProg Rs ds) η (desugar Rs t) v := by
  induction Rs with
  | nil => intro pk pk' ds h p η t v e; cases h; exact e
  | cons R Rs ih =>
    intro pk pk' ds ⟨pk₁, hp, hA, hR⟩ p η t v e
    exact ih pk₁ pk' _ hR (read_eval R pk pk₁ hp ds hA e)

/-! ## Theorem Adequacy on Jlt -/

/-- The standard on the forms of the kernel: elsewhere it is not asked. -/
def kernelStd (St : Std S) (kernel : S.Form → Bool) : Std S :=
  { St with op := fun φ vs => if kernel φ then St.op φ vs else none }

omit [DecidableEq S.Form] in
theorem eval_kernel (kernel : S.Form → Bool) {pk : Pick S} {ds : List (Defn S)} {p : Nat}
    {η : Fin p → (kernelStd St kernel).Val} {t : Tree S p} {v : (kernelStd St kernel).Val}
    (e : Eval (kernelStd St kernel) pk ds η t v) : Eval St pk ds (p := p) η t v := by
  induction e with
  | param i => exact .param i
  | form _ hop ih =>
    refine .form ih ?_
    simp only [kernelStd] at hop
    split at hop
    · exact hop
    · cases hop
  | call _ hd h _ iha ihb => exact .call iha hd h ihb
  | use _ hd h _ iha ihb => exact .use iha hd h ihb
  | cond_t _ ht _ ihc iha => exact .cond_t ihc ht iha
  | cond_f _ hf _ ihc ihb => exact .cond_f ihc hf ihb
  | loop _ hm _ _ hd h h0 _ ihn ihz ihc ihs => exact .loop ihn hm ihz ihc hd h h0 ihs

/-- **Theorem Adequacy on Jlt.**  A test `t` that has the value `v` under the
standard (Corollary Defined, with condition (f)), in a program that adequate
readings carry into a kernel: the meaning of the test, the normal form of the
image of what it is read as, is the image of `v`.  Clauses are asked to be
adequate, and forms to have values, in the kernel only. -/
theorem adequacy_sugar (kernel : S.Form → Bool) (T : Tgt S (kernelStd St kernel))
    (pk pk' : Pick S) (ds : List (Defn S)) (Rs : List (Reading S))
    (hR : AdequateList St pk ds Rs pk') (F : NormalForms T (desugarProg Rs ds)) (A : Adequate T)
    (Y : TypeSystem (kernelStd St kernel)) (E : Nat → Scheme Y.Ty) (D : Guards S) (L : Domains Y D)
    (R : Restricts Y E pk' (desugarProg Rs ds)) (W : WF D (desugarProg Rs ds))
    (H : WT Y E (desugarProg Rs ds)) (I : ImageOK T Y E) (t : Tree S 0)
    (ht : (desugar Rs t).WF D (desugarProg Rs ds) (desugarProg Rs ds).length false [])
    (N : Names Y.Ty) (τ : Y.Ty) (hτ : HasTy Y E N Fin.elim0 (desugar Rs t) τ)
    {v : St.Val} (e : Eval St pk ds Fin.elim0 t v) :
    T.nf (image T .own Fin.elim0 (desugar Rs t)) = T.img v := by
  obtain ⟨w, ew, _, _, hw⟩ := adequacy_test T pk' _ F A Y E D L R W H I _ ht N τ hτ
  have : v = w := deterministic (desugar_eval Rs pk pk' ds hR e) (eval_kernel kernel ew)
  rw [this]; exact hw

end Jlt.Desugar
