import Jlt.Desugar
import Jlt.Model

/-!
# A counted loop as sugar

`for (size_t i = 0; i < n; ++i) x = x + 1;` as a form `count(n, x)` without a
clause, which the standard gives the value `x + n`, and its reading, the fold of
the step `s(x, i) = x + 1`.  The reading is adequate (`loop_adequate`), by
induction on the count, and `example8` applies `adequacy_sugar`.
-/

set_option autoImplicit false

namespace Jlt.Loop
open Jlt.Templates Jlt.Types Jlt.Model Jlt.Desugar

/-- **The loop of the model is the loop of Listing 3.**  Where the step `f` gives
`g` of the accumulator, whatever the index, the loop gives `times g z m`, so a
function that `Jlt.Restriction.restriction` shows to be a restriction of `times`
gives the value of the loop. -/
theorem loop_times {S : Sig} {St : Std S} {pk : Pick S} {ds : List (Defn S)} {p : Nat}
    {η : Fin p → St.Val} {f : Nat} {gs : Nat → (m : Nat) → Tree S m} {n z : Tree S p} {d : Defn S}
    {c v₀ : St.Val} {m : Nat}
    (g : St.Val → St.Val) (hd : ds[f]? = some d) (h : d.params = 2)
    (step : ∀ acc i, Eval St pk ds (fun j => stepArgs acc i Fin.elim0 (Fin.cast h j)) (Tree.inst gs d.body) (g acc))
    (hn : Eval St pk ds η n c) (hm : St.count c = some m) (hz : Eval St pk ds η z v₀) :
    Eval St pk ds η (.loop f 0 gs n z Fin.elim0) (Jlt.Gcd.times g v₀ m) :=
  .loop (vs := fun i => Jlt.Gcd.times g v₀ i) hn hm hz (fun j => j.elim0) hd h rfl
    (fun i _ => by rw [Jlt.Gcd.times_succ']; exact step _ _)

inductive F where
  | lit (k : Nat) | inc | count
  deriving DecidableEq

@[reducible] def SL : Sig :=
  { Form := F, arity := fun | .lit _ => 0 | .inc => 1 | .count => 2 }

instance : DecidableEq SL.Form := inferInstanceAs (DecidableEq F)

@[reducible] def StL : Std SL where
  Val := Nat
  op := fun
    | .lit k, _ => some k
    | .inc, vs => some (vs ⟨0, by decide⟩ + 1)
    | .count, vs => some (vs ⟨1, by decide⟩ + vs ⟨0, by decide⟩)
  truth := fun v => some (v != 0)
  count := some
  index := id

/-- The step, a definition of the program: `s(x, i) = x + 1`. -/
def prog : List (Defn SL) := [ { params := 2, body := .form F.inc (fun _ => .param 0) } ]

/-- `count(n, x)` is read as the fold of `s` over the counts below `n`, from `x`. -/
def loopReading : Reading SL where
  form := F.count
  tree := .loop 0 0 (fun _ _ => .form (F.lit 0) Fin.elim0) (.param (⟨0, by decide⟩ : Fin 2))
    (.param (⟨1, by decide⟩ : Fin 2)) Fin.elim0
  plain := fun r m h => by
    rcases h with ⟨_, _, j, _⟩ | h | h | ⟨j, _⟩
    · exact j.elim0
    · exact h
    · exact h
    · exact j.elim0

theorem loop_adequate : AdequateReading StL own (prog.map (readDefn loopReading)) loopReading := by
  intro vs v h
  cases h
  exact Eval.loop (St := StL) (c := vs ⟨0, by decide⟩) (v₀ := vs ⟨1, by decide⟩) (ws := Fin.elim0)
    (vs := fun i => vs ⟨1, by decide⟩ + i) (m := vs ⟨0, by decide⟩) (.param _) rfl (.param _) (fun j => j.elim0) rfl rfl rfl
    (fun i _ => @Eval.form SL StL own _ 2 _ F.inc _ (fun _ => vs ⟨1, by decide⟩ + i) _
      (fun _ => .param 0) rfl)

theorem earlier : Earlier [] [loopReading] := by
  refine ⟨fun Q hQ => ?_, trivial⟩
  rcases List.mem_cons.mp hQ with rfl | h
  · exact ⟨fun _ _ => ⟨by decide, fun j => j.elim0⟩, trivial, trivial, fun j => j.elim0⟩
  · cases h

/-- The test: `count(3, 4)`. -/
def test : Tree SL 0 :=
  .form F.count (two (.form (F.lit 3) Fin.elim0) (.form (F.lit 4) Fin.elim0))

/-- The kernel: every form but the loop. -/
def kernel : F → Bool | .count => false | _ => true

def DL : Guards SL where
  free := fun φ => kernel φ = true
  guards := fun _ _ _ _ => False

instance : OneKind (kernelStd StL kernel) := ⟨fun _ => ⟨_, rfl⟩, fun _ => ⟨_, rfl⟩⟩

theorem LL : Domains (oneType (kernelStd StL kernel)) DL where
  free_total := fun φ _ _ h _ vs _ => by
    cases φ with
    | lit k => exact ⟨_, rfl⟩
    | inc => exact ⟨_, rfl⟩
    | count => cases h
  sound := fun _ _ _ _ _ _ h => h.elim
  result := fun _ _ _ _ _ _ _ _ => trivial

theorem wf : WF DL (desugarProg [loopReading] prog) := by
  intro i d hd
  match i, hd with
  | 0, hd => cases hd; exact ⟨Or.inl rfl, fun _ => trivial⟩

theorem test_wf : (desugar [loopReading] test).WF DL (desugarProg [loopReading] prog)
    (desugarProg [loopReading] prog).length false [] := by
  refine ⟨by decide, ⟨_, rfl, rfl⟩, fun _ _ => ⟨Or.inl rfl, fun j => j.elim0⟩, ?_, ?_, fun j => j.elim0⟩
  · exact ⟨Or.inl rfl, fun j => j.elim0⟩
  · exact ⟨Or.inl rfl, fun j => j.elim0⟩

/-- The meaning of `count(3, 4)`, the image of what it is read as, is the image
of `7`, the value that the standard gives the loop. -/
theorem example8 :
    let ds := desugarProg [loopReading] prog
    let T := Model.T (St := kernelStd StL kernel) ds
    T.nf (image T .own Fin.elim0 (desugar [loopReading] test)) = T.img (7 : Nat) := by
  have all := @oneType_all SL (kernelStd StL kernel) _ (fun _ => oneScheme) (fun _ => ⟨()⟩)
  have hR : AdequateList StL own prog [loopReading] own :=
    ⟨own, fun _ _ => rfl, loop_adequate, rfl⟩
  have lit : ∀ k, Eval StL own prog Fin.elim0 (.form (F.lit k) Fin.elim0) k := fun k =>
    @Eval.form SL StL own prog 0 _ (F.lit k) _ Fin.elim0 k (fun j => j.elim0) rfl
  have e : Eval StL own prog Fin.elim0 test (7 : Nat) := by
    refine @Eval.form SL StL own prog 0 _ F.count _ (two 3 4) 7 (fun j => ?_) rfl
    match j with
    | ⟨0, _⟩ => exact lit 3
    | ⟨1, _⟩ => exact lit 4
  exact adequacy_sugar kernel _ own own prog [loopReading] hR
    (normalForms _ (ordered_of_WF DL _ wf)) (adequate _) (oneType _) (fun _ => oneScheme) DL LL
    (restricts_own _ _ _) wf (fun _ d _ _ => all d.body _ _) (imageOK _ _ _) test test_wf (oneScheme.names ()) ()
    (all _ _ _) e

end Jlt.Loop
