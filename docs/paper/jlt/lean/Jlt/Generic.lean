import Jlt.Count
import Jlt.Types

/-!
# Templates in the machine: instantiation as a stated rule

The standard never states instantiation as substitution.  It says when an
instance exists, "the function template specialization is implicitly
instantiated when the specialization is referenced in a context that requires a
function definition to exist" ([temp.inst]/5), and names the act, "The act of
instantiating a function, a variable, a class ... is referred to as template
instantiation" ([temp.spec.general]/1), but not what the instance computes.
That is a hole in the text, and `Local.X.use` plugs it with a stated rule: a use
runs the template's body with the required expressions, resolved at the types of
this use, put for the calls the constraint names (`Stmt.inst`).  A constrained
parameter `template <C T>` introduces the constraint `C<T>` ([temp.param]/4:
"let E′ be C<T>"); for a compound requirement "Substitution of template
arguments (if any) into the expression is performed"
([expr.prim.req.compound]/1); "The constraint is satisfied if and only if
evaluation of E results in true" ([temp.constr.atomic]/3).

The rule is right only for a body that keeps Rule 2, which uses a value of a type
parameter only in the ways the constraint names, because only then is the
instance determined by the finite record of required expressions.  Rule 2 is the
boundary of the rule, as Rule 1 is the boundary of assignment: a call that the
constraint names, `field`, has no rule of its own, and the trees have no other
way to act on a value of a parameter type that the type check at the
definition admits (`Types.WT` with the archetype among the choices, below);
the machine itself runs any body.  That the compiler's instance is this
substitution is a condition on the compiler's tree (the paper's Definition Use),
not something the machine proves.

* `eval_of_xT`, `x_of_evalT`: on `return e;` bodies the machine agrees with
  `Eval` at the pick `own`, for calls and uses; `machine_image` composes with
  `Templates.adequacy`.
* `use_iff_call`: a use runs exactly as a call of the instance
  `Fn.inst fs D`, with the template's modes.
* `byte_test`, `size_test`: Listing 2's template at `byte` and at `size_t`.
* `use_defined`: under the type check at the definition, a use whose record
  and arguments are of the right types is well typed and has exactly one value
  on the machine, the one `Eval` and the image give; `flip_size_defined`
  discharges every hypothesis on Listing 2.
* `bad_not_WT`, `stray_not_WT`, `bad_byte_runs`, `bad_size_stuck`: what the
  check excludes, and that the machine alone does not.
* `count_of_typed`: `hn` of `Local.loop_iff` from typing; `field_by_value`:
  passing argument trees by name agrees with evaluating them first.
* `ren_typed`, `WT_of_arch`, `use_defined_arch`: typed at the archetype is
  typed at every choice, where each choice is the archetype renamed; `arch_WT`
  and `WT_iff_arch` discharge this for `HasBitFlip`.
-/

set_option autoImplicit false

namespace Jlt.Generic

open Jlt.Templates Jlt.Local

section General

open Jlt.Machine

variable {S : Sig} {St : Std S} {M : Modes} {ds : List (Fn S)} {dsT : List (Defn S)}

/-- Trees whose calls and uses satisfy `P`, with calls of fields allowed (in a
template's body) and the required expressions of a use of the same kind; no
loop. -/
def ClosedT (P : Nat → Prop) : {n : Nat} → Tree S n → Prop
  | _, .param _ => True
  | _, .call f _ args => P f ∧ ∀ j, ClosedT P (args j)
  | _, .form _ args => ∀ j, ClosedT P (args j)
  | _, .cond c a b => ClosedT P c ∧ ClosedT P a ∧ ClosedT P b
  | _, .field _ _ args => ∀ j, ClosedT P (args j)
  | _, .use f _ fs args => P f ∧ (∀ r m, ClosedT P (fs r m)) ∧ ∀ j, ClosedT P (args j)
  | _, .loop .. => False

theorem closedT_subst {P : Nat → Prop} {p q : Nat} (τ : Fin p → Tree S q) (hτ : ∀ i, ClosedT P (τ i))
    (t : Tree S p) (ht : ClosedT P t) : ClosedT P (Tree.subst τ t) := by
  induction t with
  | param i => exact hτ i
  | call _ _ _ ih => simp only [Tree.subst, ClosedT] at *; exact ⟨ht.1, fun j => ih j τ hτ (ht.2 j)⟩
  | form _ _ ih => simp only [Tree.subst, ClosedT] at *; exact fun j => ih j τ hτ (ht j)
  | field _ _ _ ih => simp only [Tree.subst, ClosedT] at *; exact fun j => ih j τ hτ (ht j)
  | use _ _ _ _ _ ih =>
    simp only [Tree.subst, ClosedT] at *; exact ⟨ht.1, ht.2.1, fun j => ih j τ hτ (ht.2.2 j)⟩
  | cond _ _ _ ihc iha ihb =>
    simp only [Tree.subst, ClosedT] at *; exact ⟨ihc τ hτ ht.1, iha τ hτ ht.2.1, ihb τ hτ ht.2.2⟩
  | loop => exact ht.elim

/-- An instance of a closed body at closed required expressions is closed, and
has no call of a field left. -/
theorem closedT_inst {P : Nat → Prop} (fs : Nat → (m : Nat) → Tree S m)
    (hfs : ∀ r m, ClosedT P (fs r m)) {p : Nat} (t : Tree S p) (ht : ClosedT P t) :
    ClosedT P (Tree.inst fs t) := by
  induction t with
  | param => exact trivial
  | call _ _ _ ih => simp only [Tree.inst, ClosedT] at *; exact ⟨ht.1, fun j => ih j (ht.2 j)⟩
  | form _ _ ih => simp only [Tree.inst, ClosedT] at *; exact fun j => ih j (ht j)
  | field r k _ ih =>
    simp only [Tree.inst, ClosedT] at *
    exact closedT_subst _ (fun j => ih j (ht j)) _ (hfs r k)
  | use _ _ _ _ ihg ih =>
    simp only [Tree.inst, ClosedT] at *
    exact ⟨ht.1, fun r m => ihg r m (ht.2.1 r m), fun j => ih j (ht.2.2 j)⟩
  | cond _ _ _ ihc iha ihb =>
    simp only [Tree.inst, ClosedT] at *; exact ⟨ihc ht.1, iha ht.2.1, ihb ht.2.2⟩
  | loop => exact ht.elim

theorem binding_getX {n : Nat} {m : Mode} {t : Tree S n} {F : Frame n} {σ σ' : Store St}
    {v : St.Val} {l : Nat} (hl : binding m t F.loc = some l) (r : X St M ds F σ (.ex t) (.val v) σ') :
    σ[l]? = some v := by
  cases m <;> cases t <;> simp [binding] at hl
  subst hl
  cases r
  assumption

/-- The frame of a call or use holds the values of the arguments. -/
theorem callee_holds (f : Nat) {n k q : Nat} {F : Frame n} {σ : Store St} {args : Fin k → Tree S n}
    {vs : Fin k → St.Val} (ra : ∀ j, X St M ds F σ (.ex (args j)) (.val (vs j)) σ) (h : q = k) :
    Holds (callee M f F args vs σ h).loc (alloc (bindings M f F.loc args) vs σ).1
      (fun i => vs (Fin.cast h i)) :=
  fun i => alloc_get _ _ σ (fun j _ hl => binding_getX hl (ra j)) (Fin.cast h i)

/-- What `X` gives back to `Eval`, on closed trees and on `return e;`. -/
def BackE (St : Std S) (dsT : List (Defn S)) {n : Nat} (F : Frame n) (σ : Store St) :
    Code S n → Res St.Val → Store St → Prop
  | .ex t, .val v, _ => ClosedT (· < dsT.length) t → ∀ η, Holds F.loc σ η → Eval St own dsT η t v
  | .st (.ret t), .ret v, _ => ClosedT (· < dsT.length) t → ∀ η, Holds F.loc σ η → Eval St own dsT η t v
  | _, _, _ => True

/-- **G3**, machine ⇒ values, for calls and uses: where `ds` holds the
definitions and templates of `dsT` as `return e;`. -/
theorem eval_of_xT (hpre : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ds[i]? = some (lift d))
    (hcl : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ClosedT (· < dsT.length) d.body)
    {n : Nat} {F : Frame n} {σ σ' : Store St} {c : Code S n} {o : Res St.Val}
    (r : X St M ds F σ c o σ') : BackE St dsT F σ c o σ' := by
  induction r with
  | read i hv => intro _ η hη; rw [hη i] at hv; cases hv; exact .param i
  | form σs h0 hargs hop ih =>
    intro ht η hη; subst h0
    have hc := chain_const σs (fun j => keeps (hargs j))
    exact .form (fun j => ih j (ht j) η (by rw [hc]; exact hη)) hop
  | @call n F σ f k args vs D v σ' σs h0 hargs hD h _ iha ihb =>
    intro ⟨hf, ha⟩ η hη; subst h0
    have hc := chain_const σs (fun j => keeps (hargs j))
    have hd := List.getElem?_eq_getElem hf
    rw [hpre _ _ hd] at hD; cases hD
    have ra : ∀ j, X St M ds F (σs (Fin.last k)) (.ex (args j)) (.val (vs j)) (σs (Fin.last k)) :=
      fun j => by have := hargs j; rwa [hc j.castSucc, hc j.succ, ← hc (Fin.last k)] at this
    exact .call (fun j => iha j (ha j) η (by rw [hc]; exact hη)) hd h
      (ihb (hcl _ _ hd) _ (callee_holds f ra h))
  | @use n F σ f k fs args vs D v σ' σs h0 hargs hD h _ iha ihb =>
    intro ⟨hf, hfs, ha⟩ η hη; subst h0
    have hc := chain_const σs (fun j => keeps (hargs j))
    have hd := List.getElem?_eq_getElem hf
    rw [hpre _ _ hd] at hD; cases hD
    have ra : ∀ j, X St M ds F (σs (Fin.last k)) (.ex (args j)) (.val (vs j)) (σs (Fin.last k)) :=
      fun j => by have := hargs j; rwa [hc j.castSucc, hc j.succ, ← hc (Fin.last k)] at this
    exact .use (pk := own) (fun j => iha j (ha j) η (by rw [hc]; exact hη)) hd h
      (ihb (closedT_inst fs hfs _ (hcl _ _ hd)) _ (callee_holds f ra h))
  | cond_t rc ht _ ihc iha =>
    intro ⟨h1, h2, _⟩ η hη
    exact .cond_t (ihc h1 η hη) ht (iha h2 η (by rw [show _ = _ from keeps rc]; exact hη))
  | cond_f rc hf _ ihc ihb =>
    intro ⟨h1, _, h3⟩ η hη
    exact .cond_f (ihc h1 η hη) hf (ihb h3 η (by rw [show _ = _ from keeps rc]; exact hη))
  | ret _ ih => exact ih
  | _ => trivial

/-- **G3**, values ⇒ machine, for calls and uses, from every store and frame
that hold `η`; the store is left as found. -/
theorem x_of_evalT (hpre : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ds[i]? = some (lift d))
    (hcl : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ClosedT (· < dsT.length) d.body)
    {p : Nat} {η : Fin p → St.Val} {t : Tree S p} {v : St.Val} (e : Eval St own dsT η t v) :
    ClosedT (· < dsT.length) t → ∀ (F : Frame p) (σ : Store St), Holds F.loc σ η →
      X St M ds F σ (.ex t) (.val v) σ := by
  induction e with
  | param i => intro _ F σ hσ; exact .read i (hσ i)
  | form _ hop ih => intro ht F σ hσ; exact .form (fun _ => σ) rfl (fun j => ih j (ht j) F σ hσ) hop
  | @call _ η f k args vs d v _ hd h _ iha ihb =>
    intro ⟨_, ha⟩ F σ hσ
    have ra := fun j => iha j (ha j) F σ hσ
    have r := X.call (fun _ => σ) rfl ra (hpre _ _ hd) h
      (.ret (ihb (hcl _ _ hd) _ _ (callee_holds f ra h)))
    rwa [call_store r] at r
  | @use _ η f k fs args vs d v _ hd h _ iha ihb =>
    intro ⟨_, hfs, ha⟩ F σ hσ
    have ra := fun j => iha j (ha j) F σ hσ
    have r := X.use (fs := fs) (fun _ => σ) rfl ra (hpre f d hd) h
      (.ret (ihb (closedT_inst fs hfs _ (hcl f d hd)) _ _ (callee_holds f ra h)))
    rwa [call_store r] at r
  | cond_t _ ht _ ihc iha =>
    intro hc F σ hσ; exact .cond_t (ihc hc.1 F σ hσ) ht (iha hc.2.1 F σ hσ)
  | cond_f _ hf _ ihc ihb =>
    intro hc F σ hσ; exact .cond_f (ihc hc.1 F σ hσ) hf (ihb hc.2.2 F σ hσ)
  | loop => intro h; exact h.elim

/-- **G3 with `Templates.adequacy`**: the machine's value of a closed test, uses
of templates among its parts, is the normal form of its dictionary-passing
image, under exactly the hypotheses of `Templates.adequacy`, the image of the
test well typed among them. -/
theorem machine_image (T : Tgt S St) (NF : NormalForms T dsT)
    (agrees : ∀ φ vs v, St.op φ vs = some v → T.nf (T.cl φ (fun j => T.img (vs j))) = T.img v)
    (hpre : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ds[i]? = some (lift d))
    (hcl : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ClosedT (· < dsT.length) d.body)
    {t : Tree S 0} (ht : ClosedT (· < dsT.length) t) (hok : T.ok (image T .own Fin.elim0 t))
    {F : Frame 0} {σ σ' : Store St} {v : St.Val}
    (r : X St M ds F σ (.ex t) (.val v) σ') : T.nf (image T .own Fin.elim0 t) = T.img v :=
  (adequacy T dsT NF agrees (eval_of_xT hpre hcl r ht Fin.elim0 (fun i => i.elim0)) hok).2.1

/-- **G4.**  A use of the template `f` at the record `fs` runs exactly as a call
of its instance `Fn.inst fs D`, placed at `g` with the template's modes. -/
theorem use_iff_call {f g k : Nat} {D : Fn S} {fs : Nat → (m : Nat) → Tree S m}
    (hf : ds[f]? = some D) (hg : ds[g]? = some (D.inst fs)) (hM : ∀ i, M g i = M f i)
    {n : Nat} {F : Frame n} {σ σ' : Store St} {args : Fin k → Tree S n} {v : St.Val} :
    X St M ds F σ (.ex (.use f k fs args)) (.val v) σ' ↔ X St M ds F σ (.ex (.call g k args)) (.val v) σ' := by
  have hb : bindings M g F.loc args = bindings M f F.loc args := by funext j; simp [bindings, hM]
  have hc : ∀ {q : Nat} (vs : Fin k → St.Val) (σl : Store St) (h : q = k),
      callee M g F args vs σl h = callee M f F args vs σl h := by
    intro q vs σl h; simp only [callee, hb, hM]
  constructor
  · intro r
    cases r with
    | @use _ _ _ _ _ _ _ vs D' _ _ σs h0 hargs hD h rb =>
      rw [hf] at hD; cases hD
      refine .call σs h0 hargs hg h ?_
      rw [hc, hb]; exact rb
  · intro r
    cases r with
    | @call _ _ _ _ _ _ vs D' _ _ σs h0 hargs hD h rb =>
      rw [hg] at hD; cases hD
      refine .use σs h0 hargs hf h ?_
      rw [hc, hb] at rb; exact rb

/-! ## Rule 2 as a hypothesis, with its consequence

The judgement of `Jlt.Types`, in a line each:

* `TypeSystem`: types `Ty`, each a set of values (`mem`), and `form φ as b`,
  that the form `φ` takes parts of the types `as` to a result of the type `b`;
* `HasTy Y E N Γ t τ`: `t` has the type `τ` where its parameters have the
  types `Γ` and the fields of the record the types `N`; a field has the types
  `N` gives it, a call and a use pick a choice of the callee's scheme `E f`;
* `WT Y E ds`: each body has its result type at every choice `c` of its
  scheme, with `Γ := dom c` and `N := names c`.

`WT` is the meet over the choices of the check that C++ makes at a use.  It is
the check at the definition, against only what the constraint names, exactly
where the choices include the archetype: a type with no value at which no form
and no condition is typed, so that a value of the parameter type can only be
passed on or given to a field of the record (`bad_not_WT`, `stray_not_WT`).
Without the archetype, a form typed at every choice the constraint allows is
accepted, as C++ accepts `~x` at every instance.  With it, the archetype alone
suffices: `WT_of_arch` below. -/

/-- **R2**, instantiation is substitution and cannot fail.  For a template whose
body passes the check (`H`), at a use whose record supplies each required
expression at the types the choice `c` names (`hfs`) and whose arguments are of
the types of the parameters (`hargs`): (i) the instance is well typed, the check
that C++ makes at the use; (ii) at all argument values of those types the
machine gives the use exactly one value, of the result's type, and leaves the
store as it found it; (iii) that value is the one `Eval` gives, and the normal
form of the image, where that is well typed, in every target where
`Templates.values` holds. -/
theorem use_defined (Y : Types.TypeSystem St) (E : Nat → Types.Scheme Y.Ty) (D : Guards S)
    (L : Types.Domains Y D) (W : WF D dsT) (H : Types.WT Y E dsT)
    (hpre : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ds[i]? = some (lift d))
    (hcl : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ClosedT (· < dsT.length) d.body)
    {p f k : Nat} {fs : Nat → (m : Nat) → Tree S m} {args : Fin k → Tree S p} {d : Defn S}
    (hd : dsT[f]? = some d) (hw : (Tree.use f k fs args).WF D dsT dsT.length false [])
    (hc : ClosedT (· < dsT.length) (Tree.use f k fs args))
    (N : Types.Names Y.Ty) (Γ : Fin p → Y.Ty) (c : (E f).Choice)
    (hfs : ∀ r m, Types.HasTy Y E N (fun i : Fin m => ((E f).names c).dom r m i.val) (fs r m)
      (((E f).names c).cod r m))
    (hargs : ∀ j, Types.HasTy Y E N Γ (args j) ((E f).dom c j.val)) :
    Types.HasTy Y E N (fun i : Fin d.params => (E f).dom c i.val) (Tree.inst fs d.body) ((E f).cod c) ∧
    ∀ η, (∀ i, Y.mem (Γ i) (η i)) → ∀ (F : Frame p) (σ : Store St), Holds F.loc σ η →
      ∃ v, X St M ds F σ (.ex (.use f k fs args)) (.val v) σ ∧ Y.mem ((E f).cod c) v ∧
        (∀ v' σ', X St M ds F σ (.ex (.use f k fs args)) (.val v') σ' → v' = v ∧ σ' = σ) ∧
        Eval St own dsT η (.use f k fs args) v ∧
        ∀ (T : Tgt S St), NormalForms T dsT →
          (∀ φ vs v, St.op φ vs = some v → T.nf (T.cl φ (fun j => T.img (vs j))) = T.img v) →
          ∀ R, T.ok (image T R (fun i => T.img (η i)) (.use f k fs args)) →
            T.nf (image T R (fun i => T.img (η i)) (.use f k fs args)) = T.img v := by
  refine ⟨Types.inst_typed fs hfs (H f d hd c), fun η hη F σ hσ => ?_⟩
  have hno := noUse_of_WF D dsT dsT.length _ [] hw
  have RO := Types.restricts_own Y E dsT
  obtain ⟨v, e, -, hm⟩ := Types.tree_total Y E D L own dsT RO dsT.length false
    (fun g _ => Types.defined Y E D L own dsT RO W H g) N Types.noFields _ [] hw Γ _
    (.use c hfs hargs) (fun r m hu => absurd hu (hno r m)) η hη (fun _ h => by cases h)
  rw [inst_of_noUse _ _ hno] at e
  have r := x_of_evalT (M := M) (ds := ds) hpre hcl e hc F σ hσ
  refine ⟨v, r, hm, fun v' σ' r' => ?_, e, fun T NF ag => values T dsT NF ag e⟩
  obtain ⟨h1, h2⟩ := det r' r
  cases h1; exact ⟨rfl, h2⟩

/-- **R4**: a bound well typed at the counter type counts, which is the
hypothesis `hn` of `Local.loop_iff`. -/
theorem count_of_typed (Y : Types.TypeSystem St) (E : Nat → Types.Scheme Y.Ty) (D : Guards S)
    (L : Types.Domains Y D) (pk : Pick S) (R : Types.Restricts Y E pk dsT) (W : WF D dsT)
    (H : Types.WT Y E dsT) {p : Nat} {η : Fin p → St.Val} {t : Tree S p}
    (hw : t.WF D dsT dsT.length false []) (N : Types.Names Y.Ty) (Γ : Fin p → Y.Ty)
    (ht : Types.HasTy Y E N Γ t Y.count) (hη : ∀ i, Y.mem (Γ i) (η i)) :
    ∀ c, Eval St pk dsT η t c → ∃ m, St.count c = some m := by
  have hno := noUse_of_WF D dsT dsT.length _ [] hw
  obtain ⟨v, -, e, hm⟩ := Types.tree_total Y E D L pk dsT R dsT.length false
    (fun g _ => Types.defined Y E D L pk dsT R W H g) N Types.noFields t [] hw Γ _ ht
    (fun r m hu => absurd hu (hno r m)) η hη (fun _ h => by cases h)
  rw [inst_of_noUse _ _ hno] at e
  intro c ec
  rw [← deterministic e ec]
  exact Y.count_some v hm

/-- **R5**: `Tree.inst` puts the argument trees of a call of a field into the
required expression, by name; C++ evaluates them first.  Where every argument
has a value and the required expression has one at those values, as the typing
of `use_defined` gives (`Types.tree_total`, `Types.Fields`), the two agree. -/
theorem field_by_value {pk : Pick S} {q m : Nat} {η : Fin q → St.Val} {τ : Fin m → Tree S q}
    {ws : Fin m → St.Val} {e : Tree S m} (hτ : ∀ i, Eval St pk dsT η (τ i) (ws i))
    (he : ∃ u, Eval St pk dsT ws e u) {v : St.Val} :
    Eval St pk dsT η (Tree.subst τ e) v ↔ Eval St pk dsT ws e v := by
  obtain ⟨u, hu⟩ := he
  refine ⟨fun h => ?_, fun h => eval_subst h τ hτ⟩
  rw [deterministic h (eval_subst hu τ hτ)]; exact hu

/-! ## The archetype suffices

`WT` asks for the body's type at every choice.  Where every choice is the image
of the archetype under a renaming of types that the judgement respects, the
check at the archetype alone gives the rest: what is typed at `T` open is typed
at every type put for `T`.  This is the substitution lemma, proved by induction
on the typing, and it is what makes the archetype the check at the definition. -/

/-- The records `N` with each type renamed by `f`. -/
def rename {Ty : Type} (f : Ty → Ty) (N : Types.Names Ty) : Types.Names Ty :=
  ⟨fun r k i => f (N.dom r k i), fun r k => f (N.cod r k)⟩

/-- A renaming of types that the judgement respects: `ty` maps types to types,
and `ch f` maps the choices of the callee `f` so that its parameters, result
and record follow `ty`.  What it assumes, and nothing more: each form typed at
some types is typed at their images (`form`); the types of conditions and of
counters stay (`truth`, `count`); and the scheme of every definition is closed
under `ty`, so a call or use at one choice has a choice at the renamed types
(`dom`, `cod`, `names`).  For a callee that is itself a template this is the
subsumption of constraints: where the body calls `g<T>`, `g`'s constraint must
allow every type put for `T`.  Nothing is assumed of the callees' bodies. -/
structure Ren (Y : Types.TypeSystem St) (E : Nat → Types.Scheme Y.Ty) where
  ty : Y.Ty → Y.Ty
  ch : ∀ f, (E f).Choice → (E f).Choice
  form : ∀ φ as b, Y.form φ as b → Y.form φ (fun j => ty (as j)) (ty b)
  truth : ty Y.truth = Y.truth
  count : ty Y.count = Y.count
  dom : ∀ f c i, (E f).dom (ch f c) i = ty ((E f).dom c i)
  cod : ∀ f c, (E f).cod (ch f c) = ty ((E f).cod c)
  names : ∀ f c, (E f).names (ch f c) = rename ty ((E f).names c)

/-- **Substitution**: a typing transports along a renaming that the judgement
respects, the parameters, the record and the result renamed with it. -/
theorem ren_typed {Y : Types.TypeSystem St} {E : Nat → Types.Scheme Y.Ty} (ρ : Ren Y E)
    {N : Types.Names Y.Ty} {p : Nat} {Γ : Fin p → Y.Ty} {t : Tree S p} {τ : Y.Ty}
    (h : Types.HasTy Y E N Γ t τ) :
    Types.HasTy Y E (rename ρ.ty N) (fun i => ρ.ty (Γ i)) t (ρ.ty τ) := by
  induction h with
  | param i => exact .param i
  | form hf _ ih => exact .form (ρ.form _ _ _ hf) ih
  | call c _ ih => rw [← ρ.cod]; exact .call (ρ.ch _ c) (fun j => by rw [ρ.dom]; exact ih j)
  | field _ ih => exact .field ih
  | use c _ _ ihg ih =>
    rw [← ρ.cod]
    refine .use (ρ.ch _ c) (fun r m => ?_) (fun j => by rw [ρ.dom]; exact ih j)
    rw [ρ.names]; exact ihg r m
  | cond _ _ _ ihc iha ihb => exact .cond (ρ.truth ▸ ihc) iha ihb
  | loop c _ h0 h1 h2 _ _ _ ihg ihn ihz ihc =>
    exact .loop (ρ.ch _ c) (fun r m => by rw [ρ.names]; exact ihg r m) (by rw [ρ.dom, h0]) (by rw [ρ.dom, h1, ρ.count]) (by rw [ρ.cod, h2])
      (ρ.count ▸ ihn) ihz (fun j => by rw [ρ.dom]; exact ihc j)

/-- **Typed at the archetype, typed at every choice.**  If every definition's
body has its type at one choice `a g` of its scheme, and every choice `c` is
the image of `a g` under a renaming `ρ g c` that the judgement respects, then
the program passes `WT`. -/
theorem WT_of_arch {Y : Types.TypeSystem St} {E : Nat → Types.Scheme Y.Ty} (ds : List (Defn S))
    (a : ∀ g, (E g).Choice) (ρ : ∀ g, (E g).Choice → Ren Y E) (hρ : ∀ g c, (ρ g c).ch g (a g) = c)
    (HA : ∀ (g : Nat) (d : Defn S), ds[g]? = some d → Types.HasTy Y E ((E g).names (a g))
      (fun i : Fin d.params => (E g).dom (a g) i.val) d.body ((E g).cod (a g))) :
    Types.WT Y E ds := by
  intro g d hd c
  have h := ren_typed (ρ g c) (HA g d hd)
  have e : (fun i : Fin d.params => (ρ g c).ty ((E g).dom (a g) i.val)) = fun i => (E g).dom c i.val :=
    funext fun i => by rw [← (ρ g c).dom, hρ]
  rw [e, ← (ρ g c).names, ← (ρ g c).cod, hρ] at h
  exact h

/-- **R2 from the archetype**: `use_defined` with the check at the archetype
alone in place of `WT`. -/
theorem use_defined_arch (Y : Types.TypeSystem St) (E : Nat → Types.Scheme Y.Ty) (D : Guards S)
    (L : Types.Domains Y D) (W : WF D dsT)
    (a : ∀ g, (E g).Choice) (ρ : ∀ g, (E g).Choice → Ren Y E) (hρ : ∀ g c, (ρ g c).ch g (a g) = c)
    (HA : ∀ (g : Nat) (d : Defn S), dsT[g]? = some d → Types.HasTy Y E ((E g).names (a g))
      (fun i : Fin d.params => (E g).dom (a g) i.val) d.body ((E g).cod (a g)))
    (hpre : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ds[i]? = some (lift d))
    (hcl : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ClosedT (· < dsT.length) d.body)
    {p f k : Nat} {fs : Nat → (m : Nat) → Tree S m} {args : Fin k → Tree S p} {d : Defn S}
    (hd : dsT[f]? = some d) (hw : (Tree.use f k fs args).WF D dsT dsT.length false [])
    (hc : ClosedT (· < dsT.length) (Tree.use f k fs args))
    (N : Types.Names Y.Ty) (Γ : Fin p → Y.Ty) (c : (E f).Choice)
    (hfs : ∀ r m, Types.HasTy Y E N (fun i : Fin m => ((E f).names c).dom r m i.val) (fs r m)
      (((E f).names c).cod r m))
    (hargs : ∀ j, Types.HasTy Y E N Γ (args j) ((E f).dom c j.val)) :
    Types.HasTy Y E N (fun i : Fin d.params => (E f).dom c i.val) (Tree.inst fs d.body) ((E f).cod c) ∧
    ∀ η, (∀ i, Y.mem (Γ i) (η i)) → ∀ (F : Frame p) (σ : Store St), Holds F.loc σ η →
      ∃ v, X St M ds F σ (.ex (.use f k fs args)) (.val v) σ ∧ Y.mem ((E f).cod c) v ∧
        (∀ v' σ', X St M ds F σ (.ex (.use f k fs args)) (.val v') σ' → v' = v ∧ σ' = σ) ∧
        Eval St own dsT η (.use f k fs args) v ∧
        ∀ (T : Tgt S St), NormalForms T dsT →
          (∀ φ vs v, St.op φ vs = some v → T.nf (T.cl φ (fun j => T.img (vs j))) = T.img v) →
          ∀ R, T.ok (image T R (fun i => T.img (η i)) (.use f k fs args)) →
            T.nf (image T R (fun i => T.img (η i)) (.use f k fs args)) = T.img v :=
  use_defined Y E D L W (WT_of_arch dsT a ρ hρ HA) hpre hcl hd hw hc N Γ c hfs hargs

end General

/-! ## Listing 2

```cpp
template <HasBitFlip T> constexpr T flip(T x) { return ~x; }
static_assert(flip<byte>(flip<byte>(0_b)) == 0_b);
```

`HasBitFlip`: `requires(T a) { { ~a } -> same_as<T>; }`.  One template body,
`return field₀(x);`, used at `byte` with the required expression `~a` at a byte,
and at `size_t` with `~a` at an unsigned value.  The paper's `!HasBitFlip<bool>`
is a fact about satisfaction, taken from the compiler, and is not stated here. -/

open Jlt.Count
open Jlt.Machine (Modes Mode Store alloc_get bindings binding)

/-- The coefficient rule of [expr.unary.op]/10 on an unsigned value: the
coefficient `r_i` of the result is 1 if `x_i` is 0, and 0 otherwise. -/
theorem scompl_coeff {w : Nat} (a : BitVec w) (i : Nat) (hi : i < w) : (~~~a).getLsbD i = !a.getLsbD i := by
  simp [hi]

theorem scompl_scompl {w : Nat} (a : BitVec w) : ~~~(~~~a) = a := by
  apply BitVec.eq_of_getLsbD_eq
  intro i hi
  rw [scompl_coeff _ _ hi, scompl_coeff _ _ hi, Bool.not_not]

/-- The template: `return field₀(x);`, `x` by value. -/
def flipT : Fn sig := ⟨1, .ret (.field 0 1 (fun _ => .param 0))⟩

/-- The required expression `~a`, at the form `φ` of this use. -/
def req (φ : Count.Form) : Nat → (m : Nat) → Tree sig m :=
  fun r m => if h : r = 0 ∧ m = 1 then .form (S := sig) φ (fun _ => .param ⟨0, by omega⟩) else blit 0

def dsG : List (Fn sig) := [flipT]

def modesG : Modes := fun _ _ => .val

theorem blit_run {n : Nat} (F : Frame n) (σ : Store St) (b : BitVec 8) :
    X St modesG dsG F σ (.ex (blit b)) (.val (Val.byte b)) σ := by
  unfold blit
  exact X.form (St := St) (φ := Form.blit b) (vs := fun j => Fin.elim0 j) (fun _ => σ) rfl
    (fun (j : Fin 0) => Fin.elim0 j) rfl

theorem slit_run {n : Nat} (F : Frame n) (σ : Store St) (k : Nat) :
    X St modesG dsG F σ (.ex (slit k)) (.val (Val.size (BitVec.ofNat 64 k))) σ := by
  unfold slit
  exact X.form (St := St) (φ := Form.lit k) (vs := fun j => Fin.elim0 j) (fun _ => σ) rfl
    (fun (j : Fin 0) => Fin.elim0 j) rfl

/-- A use of the template at the required expression of `φ`. -/
theorem use_run {n : Nat} {F : Frame n} {σ : Store St} {t : Tree sig n} {u u' : St.Val}
    (φ : Count.Form) (hop : St.op φ (fun _ => u) = some u')
    (r : X St modesG dsG F σ (.ex t) (.val u) σ) :
    X St modesG dsG F σ (.ex (.use 0 1 (req φ) (fun _ => t))) (.val u') σ := by
  have hb : bindings modesG 0 F.loc (fun _ : Fin 1 => t) = fun _ => none := by
    funext j; simp [bindings, binding, modesG]
  have hg := alloc_get (bindings modesG 0 F.loc (fun _ : Fin 1 => t)) (fun _ => u) σ
    (fun j l hl => by rw [hb] at hl; cases hl)
  have r' := X.use (fs := req φ) (D := flipT) (vs := fun _ => u) (fun _ => σ) rfl (fun _ => r) rfl rfl
    (.ret (.form (vs := fun _ => u) (fun _ => _) rfl (fun _ => .read ⟨0, by decide⟩ (hg 0)) hop))
  rwa [call_store r'] at r'

def eqB {n : Nat} (a b : Tree sig n) : Tree sig n := .form (S := sig) .beq (two a b)

def eqS {n : Nat} (a b : Tree sig n) : Tree sig n := .form (S := sig) .seq (two a b)

def flipU (φ : Count.Form) {n : Nat} (t : Tree sig n) : Tree sig n := .use 0 1 (req φ) (fun _ => t)

theorem eq_run {n : Nat} {F : Frame n} {σ : Store St} {a b : Tree sig n} {u : St.Val} {w : St.Val}
    (φ : Count.Form) (hop : St.op φ (two u u) = some w)
    (ra : X St modesG dsG F σ (.ex a) (.val u) σ) (rb : X St modesG dsG F σ (.ex b) (.val u) σ) :
    X St modesG dsG F σ (.ex (.form φ (two a b))) (.val w) σ :=
  .form (vs := two u u) (fun _ => σ) rfl (fun j => by simp only [two]; split; exact ra; exact rb) hop

/-- **G5**, at `byte`: `flip<byte>(flip<byte>(0_b)) == 0_b` runs to true, from the
empty store to the empty store. -/
theorem byte_test : X St modesG dsG F0 [] (.ex (eqB (flipU .compl (flipU .compl (blit 0))) (blit 0)))
    (.val (Val.truth true)) [] := by
  have r := use_run (u' := Val.byte (Machine.compl (Machine.compl 0))) .compl rfl
    (use_run (u' := Val.byte (Machine.compl 0)) .compl rfl (blit_run F0 [] 0))
  rw [Machine.compl_compl] at r
  exact eq_run .beq (by simp [two]) r (blit_run F0 [] 0)

/-- **G5**, at `size_t`, the same template body: `flip<size_t>(flip<size_t>(c)) == c`
runs to true for every literal `c`. -/
theorem size_test (c : Nat) :
    X St modesG dsG F0 [] (.ex (eqS (flipU .scompl (flipU .scompl (slit c))) (slit c)))
      (.val (Val.truth true)) [] := by
  have r := use_run (u' := Val.size (~~~(~~~(BitVec.ofNat 64 c)))) .scompl rfl
    (use_run (u' := Val.size (~~~(BitVec.ofNat 64 c))) .scompl rfl (slit_run F0 [] c))
  rw [scompl_scompl] at r
  exact eq_run .seq (by simp [two]) r (slit_run F0 [] c)

/-! ## The check at the definition, on Listing 2

Types as sets for `St`: bytes, counters, truth values; the archetype `arch`,
the type of `T` where only the constraint is known, with no value and no form;
and `rest`, the type of the entries of a record beyond the fields its constraint
names, constants that no form, condition, call or named field accepts.  The
choices of `HasBitFlip` are the archetype, `byte` and `size_t`; its record names
one field, `~a` at one argument of type `T`. -/

inductive Ty where
  | arch | rest | byte | size | truth

def mem : Ty → Val 64 → Prop
  | .byte, .byte _ => True
  | .size, .size _ => True
  | .truth, .truth _ => True
  | .rest, _ => True
  | _, _ => False

/-- The forms at their types, each at one choice of types. -/
def formTy : (φ : Count.Form) → (Fin (sig.arity φ) → Ty) → Ty → Prop
  | .blit _, _, b => b = .byte ∨ b = .rest
  | .compl, as, b => as ⟨0, by decide⟩ = .byte ∧ b = .byte
  | .beq, as, b => as ⟨0, by decide⟩ = .byte ∧ as ⟨1, by decide⟩ = .byte ∧ b = .truth
  | .lit _, _, b => b = .size
  | .lt, as, b => as ⟨0, by decide⟩ = .size ∧ as ⟨1, by decide⟩ = .size ∧ b = .truth
  | .inc, as, b => as ⟨0, by decide⟩ = .size ∧ b = .size
  | .scompl, as, b => as ⟨0, by decide⟩ = .size ∧ b = .size
  | .seq, as, b => as ⟨0, by decide⟩ = .size ∧ as ⟨1, by decide⟩ = .size ∧ b = .truth

def tys : Types.TypeSystem St where
  Ty := Ty
  mem := mem
  form := formTy
  truth := .truth
  count := .size
  truth_some v h := by cases v <;> simp [mem] at h ⊢
  count_some v h := by cases v <;> simp [mem] at h ⊢
  index_mem _ _ _ _ _ _ := trivial

inductive Ch where
  | arch | byte | size

def Ch.ty : Ch → Ty
  | .arch => .arch
  | .byte => .byte
  | .size => .size

/-- `HasBitFlip`'s record at a choice: field 0 at one argument is `~a`, of type
`T` to `T`; every other entry is of type `rest`. -/
def names (c : Ch) : Types.Names Ty :=
  ⟨fun r k _ => if r = 0 ∧ k = 1 then c.ty else .rest, fun r k => if r = 0 ∧ k = 1 then c.ty else .rest⟩

def flipS : Types.Scheme Ty := ⟨Ch, fun c _ => c.ty, fun c => c.ty, names⟩

def E : Nat → Types.Scheme tys.Ty := fun _ => flipS

/-- `template <HasBitFlip T> T flip(T x) { return ~x; }`, `~` from the record. -/
def flipD : Defn sig := ⟨1, .field 0 1 (fun _ => .param 0)⟩

theorem lift_flipD : lift flipD = flipT := rfl

/-- The same template with the byte complement applied to `x`. -/
def badD : Defn sig := ⟨1, .form (S := sig) .compl (fun _ => .param 0)⟩

/-- The same template calling field 1 of its record, which `HasBitFlip` does not name. -/
def strayD : Defn sig := ⟨1, .field 1 1 (fun _ => .param 0)⟩

theorem param_ty {N : Types.Names tys.Ty} {p : Nat} {Γ : Fin p → tys.Ty} {i : Fin p} {τ : tys.Ty}
    (h : Types.HasTy tys E N Γ (.param i) τ) : τ = Γ i := by
  generalize ht : Tree.param i = t at h
  cases h <;> cases ht; rfl

theorem form_ty {N : Types.Names tys.Ty} {p : Nat} {Γ : Fin p → tys.Ty} {φ : Count.Form}
    {args : Fin (sig.arity φ) → Tree sig p} {τ : tys.Ty} (h : Types.HasTy tys E N Γ (.form φ args) τ) :
    ∃ as, formTy φ as τ ∧ ∀ j, Types.HasTy tys E N Γ (args j) (as j) := by
  generalize ht : Tree.form (S := sig) φ args = t at h
  cases h <;> cases ht; exact ⟨_, ‹_›, ‹_›⟩

theorem field_ty {N : Types.Names tys.Ty} {p : Nat} {Γ : Fin p → tys.Ty} {r k : Nat}
    {args : Fin k → Tree sig p} {τ : tys.Ty} (h : Types.HasTy tys E N Γ (.field r k args) τ) :
    ∀ j, Types.HasTy tys E N Γ (args j) (N.dom r k j.val) := by
  generalize ht : Tree.field r k args = t at h
  cases h <;> cases ht; exact ‹_›

theorem eval_param {p : Nat} {η : Fin p → St.Val} {i : Fin p} {v : St.Val}
    (e : Eval St own [badD] η (.param i) v) : v = η i := by
  generalize ht : Tree.param i = t at e
  cases e <;> cases ht; rfl

/-- The archetype replaced by the type of the choice `c`; every other type stays. -/
def Ty.sub (c : Ch) : Ty → Ty
  | .arch => c.ty
  | τ => τ

/-- The archetype's choice replaced by `c`. -/
def Ch.sub (c : Ch) : Ch → Ch
  | .arch => c
  | c' => c'

/-- Putting `c` for the archetype is a renaming that the judgement respects: no
form mentions the archetype, and `HasBitFlip`'s record at the archetype becomes
its record at `c`. -/
def subR (c : Ch) : Ren tys E where
  ty := Ty.sub c
  ch _ := Ch.sub c
  form φ as b h := by
    change formTy φ as b at h; change formTy φ _ _
    cases φ <;> dsimp only [formTy] at h ⊢ <;> (try rcases h with rfl | rfl) <;> simp_all [Ty.sub]
  truth := rfl
  count := rfl
  dom _ c' _ := by cases c' <;> rfl
  cod _ c' := by cases c' <;> rfl
  names _ c' := by
    show names _ = rename _ (names c')
    simp only [names, rename, Types.Names.mk.injEq]
    constructor <;> funext r k <;> (try funext _) <;> split <;> cases c' <;> rfl

/-- **The check at the archetype is `WT`**: a program over `HasBitFlip` whose
bodies are typed at the archetype alone is typed at every choice. -/
theorem arch_WT (ds : List (Defn sig))
    (HA : ∀ (g : Nat) (d : Defn sig), ds[g]? = some d →
      Types.HasTy tys E (names .arch) (fun _ : Fin d.params => Ty.arch) d.body Ty.arch) :
    Types.WT tys E ds :=
  WT_of_arch ds (fun _ => Ch.arch) (fun _ c => subR c) (fun _ _ => rfl) HA

/-- And conversely, so the two checks are one. -/
theorem WT_iff_arch (ds : List (Defn sig)) :
    Types.WT tys E ds ↔ ∀ (g : Nat) (d : Defn sig), ds[g]? = some d →
      Types.HasTy tys E (names .arch) (fun _ : Fin d.params => Ty.arch) d.body Ty.arch :=
  ⟨fun H g d hd => H g d hd Ch.arch, arch_WT ds⟩

/-- **R1**: Listing 2's template passes the check, at the archetype and so at
every choice. -/
theorem good_WT : Types.WT tys E [flipD] := by
  refine arch_WT _ (fun g d hd => ?_)
  rcases g with _ | g
  · simp only [List.getElem?_cons_zero, Option.some.injEq] at hd; subst hd
    have h : Types.HasTy tys E (names .arch) (fun _ : Fin 1 => Ty.arch) (.field 0 1 (fun _ => .param 0))
        ((names .arch).cod 0 1) := .field (fun _ => by simp only [names, and_self, ite_true]; exact .param 0)
    exact h
  · simp at hd

/-- **R1**: the byte complement of `x` fails the check, at the archetype and at
`size_t`, though it is well typed at `byte`, the check C++ makes at a use of
`flip<byte>`. -/
theorem bad_not_WT : ¬ Types.WT tys E [badD] ∧ ¬ Types.HasTy tys E (names .size) (fun _ => Ty.size) badD.body .size ∧
    Types.HasTy tys E (names .byte) (fun _ => Ty.byte) badD.body .byte := by
  refine ⟨fun H => ?_, fun h => ?_, .form (as := fun _ => Ty.byte) ⟨rfl, rfl⟩ (fun _ => .param ⟨0, by decide⟩)⟩
  · obtain ⟨_, hf, _⟩ := form_ty (H 0 badD rfl .arch); cases hf.2
  · obtain ⟨_, hf, _⟩ := form_ty h; cases hf.2

/-- **R1**: a call of a field the constraint does not name fails the check, at every choice. -/
theorem stray_not_WT (c : Ch) :
    ¬ Types.HasTy tys E (names c) (fun _ => c.ty) strayD.body c.ty := by
  intro h
  have := param_ty (field_ty h ⟨0, by decide⟩)
  cases c <;> simp [names, Ch.ty] at this

/-! ## The contrast: the machine does not exclude the bad body -/

def dsB : List (Fn sig) := [lift badD]

theorem hpreB : ∀ (i : Nat) (d : Defn sig), [badD][i]? = some d → dsB[i]? = some (lift d) := by
  intro i d h; rcases i with _ | i
  · simp at h; subst h; rfl
  · simp at h

theorem hclB : ∀ (i : Nat) (d : Defn sig), [badD][i]? = some d → ClosedT (· < [badD].length) d.body := by
  intro i d h; rcases i with _ | i
  · simp at h; subst h; exact fun _ => trivial
  · simp at h

theorem req_closed (P : Nat → Prop) (φ : Count.Form) (r m : Nat) : ClosedT (S := sig) P (req φ r m) := by
  unfold req; split
  · exact fun _ => trivial
  · unfold blit; exact fun j => j.elim0

/-- **R3**, at `byte`: the bad body runs, from the empty store to the empty store. -/
theorem bad_byte_runs (M : Modes) :
    X St M dsB F0 [] (.ex (.use 0 1 (req .compl) (fun _ => blit 0))) (.val (Val.byte (Machine.compl 0))) [] := by
  have eb : Eval St own [badD] Fin.elim0 (blit 0) (Val.byte 0) := by
    unfold blit; exact .form (St := St) (φ := Form.blit 0) (vs := fun j => Fin.elim0 j) (fun j => j.elim0) rfl
  have e : Eval St own [badD] Fin.elim0 (.use 0 1 (req .compl) (fun _ => blit 0)) (Val.byte (Machine.compl 0)) :=
    .use (d := badD) (vs := fun _ => Val.byte 0) (fun _ => eb) rfl rfl
      (.form (vs := fun _ => Val.byte 0) (fun _ => .param _) rfl)
  exact x_of_evalT hpreB hclB e ⟨by decide, fun r m => req_closed _ _ r m, fun _ => fun j => j.elim0⟩ F0 []
    (fun i => i.elim0)

/-- **R3**, at `size_t`: the same body has no value, on the machine as under
`Eval`; only the check at the definition excludes it. -/
theorem bad_size_stuck (M : Modes) (c : Nat) (v : St.Val) (σ' : Store St) :
    ¬ X St M dsB F0 [] (.ex (.use 0 1 (req .scompl) (fun _ => slit c))) (.val v) σ' := by
  intro r
  have e := eval_of_xT hpreB hclB r ⟨by decide, fun r m => req_closed _ _ r m, fun _ => fun j => j.elim0⟩
    Fin.elim0 (fun i => i.elim0)
  cases e with
  | @use _ _ _ _ _ _ vs d _ hargs hd h hb =>
    simp only [own, List.getElem?_cons_zero, Option.some.injEq] at hd; subst hd
    have ha := hargs 0
    unfold slit at ha
    cases ha with
    | form _ hop =>
      cases hb with
      | form hargs' hop' =>
        have h0 : vs 0 = Val.size (BitVec.ofNat 64 c) := by
          simp only [St, std, Option.some.injEq] at hop; exact hop.symm
        have hp : _ = Val.size (BitVec.ofNat 64 c) := (eval_param (hargs' ⟨0, by decide⟩)).trans h0
        simp [St, std, hp] at hop'

/-! ## R2 on Listing 2, with nothing left to grant -/

/-- Every form here has a value at all parts of its types: no guards. -/
def DG : Guards sig := ⟨fun _ => True, fun _ _ _ _ => False⟩

theorem mem_byte {v : Val 64} (h : mem .byte v) : ∃ x, v = .byte x := by
  cases v <;> simp [mem] at h ⊢

theorem mem_size {v : Val 64} (h : mem .size v) : ∃ x, v = .size x := by
  cases v <;> simp [mem] at h ⊢

theorem domainsG : Types.Domains tys DG where
  free_total φ as b _ hf vs hvs := by
    change formTy φ as b at hf
    cases φ <;> dsimp only [formTy] at hf
    · exact ⟨_, rfl⟩
    · obtain ⟨x, hx⟩ := mem_byte (hf.1 ▸ hvs ⟨0, by decide⟩); simp [hx]
    · obtain ⟨x, hx⟩ := mem_byte (hf.1 ▸ hvs ⟨0, by decide⟩)
      obtain ⟨y, hy⟩ := mem_byte (hf.2.1 ▸ hvs ⟨1, by decide⟩); simp [hx, hy]
    · exact ⟨_, rfl⟩
    · obtain ⟨x, hx⟩ := mem_size (hf.1 ▸ hvs ⟨0, by decide⟩)
      obtain ⟨y, hy⟩ := mem_size (hf.2.1 ▸ hvs ⟨1, by decide⟩); simp [hx, hy]
    · obtain ⟨x, hx⟩ := mem_size (hf.1 ▸ hvs ⟨0, by decide⟩); simp [hx]
    · obtain ⟨x, hx⟩ := mem_size (hf.1 ▸ hvs ⟨0, by decide⟩); simp [hx]
    · obtain ⟨x, hx⟩ := mem_size (hf.1 ▸ hvs ⟨0, by decide⟩)
      obtain ⟨y, hy⟩ := mem_size (hf.2.1 ▸ hvs ⟨1, by decide⟩); simp [hx, hy]
  sound _ _ _ _ _ _ h := h.elim
  result φ as b hf vs v hvs hop := by
    change formTy φ as b at hf
    cases φ <;> dsimp only [formTy] at hf
    · simp only [Option.some.injEq] at hop; subst hop; rcases hf with rfl | rfl <;> trivial
    · obtain ⟨x, hx⟩ := mem_byte (hf.1 ▸ hvs ⟨0, by decide⟩)
      simp [hx] at hop; subst hop; rw [hf.2]; trivial
    · obtain ⟨x, hx⟩ := mem_byte (hf.1 ▸ hvs ⟨0, by decide⟩)
      obtain ⟨y, hy⟩ := mem_byte (hf.2.1 ▸ hvs ⟨1, by decide⟩)
      simp [hx, hy] at hop; subst hop; rw [hf.2.2]; trivial
    · simp only [Option.some.injEq] at hop; subst hop; rw [hf]; trivial
    · obtain ⟨x, hx⟩ := mem_size (hf.1 ▸ hvs ⟨0, by decide⟩)
      obtain ⟨y, hy⟩ := mem_size (hf.2.1 ▸ hvs ⟨1, by decide⟩)
      simp [hx, hy] at hop; subst hop; rw [hf.2.2]; trivial
    · obtain ⟨x, hx⟩ := mem_size (hf.1 ▸ hvs ⟨0, by decide⟩)
      simp [hx] at hop; subst hop; rw [hf.2]; trivial
    · obtain ⟨x, hx⟩ := mem_size (hf.1 ▸ hvs ⟨0, by decide⟩)
      simp [hx] at hop; subst hop; rw [hf.2]; trivial
    · obtain ⟨x, hx⟩ := mem_size (hf.1 ▸ hvs ⟨0, by decide⟩)
      obtain ⟨y, hy⟩ := mem_size (hf.2.1 ▸ hvs ⟨1, by decide⟩)
      simp [hx, hy] at hop; subst hop; rw [hf.2.2]; trivial

/-- `x` of type `size_t` in the object 0. -/
def F1 : Frame 1 := ⟨0, fun _ => 0, fun _ => true⟩

/-- **R2 at `size_t`**: `flip<size_t>(x)` has exactly one value, a `size_t`, at
every value `a` of `x`, and leaves the store; the instance is well typed.  All
hypotheses of `use_defined` are discharged here. -/
theorem flip_size_defined (a : BitVec 64) :
    Types.HasTy tys E (names .size) (fun _ : Fin 1 => Ty.size) (Tree.inst (req .scompl) flipD.body) Ty.size ∧
    ∃ v, X St modesG dsG F1 [Val.size a] (.ex (flipU .scompl (.param 0))) (.val v) [Val.size a] ∧
      mem .size v ∧
      ∀ v' σ', X St modesG dsG F1 [Val.size a] (.ex (flipU .scompl (.param 0))) (.val v') σ' →
        v' = v ∧ σ' = [Val.size a] := by
  have W : WF DG [flipD] := by
    intro i d h; rcases i with _ | i
    · simp at h; subst h; exact ⟨rfl, fun _ => trivial⟩
    · simp at h
  have hpre : ∀ (i : Nat) (d : Defn sig), [flipD][i]? = some d → dsG[i]? = some (lift d) := by
    intro i d h; rcases i with _ | i
    · simp at h; subst h; rfl
    · simp at h
  have hcl : ∀ (i : Nat) (d : Defn sig), [flipD][i]? = some d → ClosedT (· < [flipD].length) d.body := by
    intro i d h; rcases i with _ | i
    · simp at h; subst h; exact fun _ => trivial
    · simp at h
  have hw : (Tree.use (S := sig) 0 1 (req .scompl) (fun _ : Fin 1 => (.param 0 : Tree sig 1))).WF DG [flipD] [flipD].length false [] := by
    refine ⟨by decide, ⟨flipD, rfl, rfl⟩, fun r m => ?_, fun _ => trivial⟩
    unfold req; split
    · exact ⟨Or.inl trivial, fun _ => trivial⟩
    · exact ⟨Or.inl trivial, fun j => j.elim0⟩
  have hfs : ∀ r m, Types.HasTy tys E (names .size) (fun i : Fin m => ((E 0).names .size).dom r m i.val)
      (req .scompl r m) (((E 0).names .size).cod r m) := by
    intro r m
    by_cases hr : r = 0 ∧ m = 1
    · obtain ⟨rfl, rfl⟩ := hr
      exact .form (as := fun _ => Ty.size) ⟨rfl, rfl⟩ (fun _ => .param _)
    · simp only [req, E, flipS, names, hr, dite_false, ite_false]
      exact .form (as := fun j => j.elim0) (Or.inr rfl) (fun j => j.elim0)
  have R := use_defined (M := modesG) (ds := dsG) tys E DG domainsG W good_WT hpre hcl (f := 0) (d := flipD) rfl hw
    (p := 1) (args := fun _ => .param 0) ⟨by decide, fun r m => req_closed _ _ r m, fun _ => trivial⟩ (names .size) (fun _ => Ty.size) Ch.size hfs
    (fun _ => .param 0)
  obtain ⟨v, r, hm, hu, -⟩ := R.2 (fun _ => Val.size a) (fun _ => trivial) F1 [Val.size a] (fun _ => rfl)
  exact ⟨R.1, v, r, hm, hu⟩

end Jlt.Generic
