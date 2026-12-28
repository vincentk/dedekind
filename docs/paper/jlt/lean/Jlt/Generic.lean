import Jlt.Count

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
way to act on a value of a parameter type.  That the compiler's instance is this
substitution is a condition on the compiler's tree (the paper's Definition Use),
not something the machine proves.

* `eval_of_xT`, `x_of_evalT`: on `return e;` bodies the machine agrees with
  `Eval` at the pick `own`, for calls and uses; `machine_image` composes with
  `Templates.adequacy`.
* `use_iff_call`: a use runs exactly as a call of the instance
  `Fn.inst fs D`, with the template's modes.
* `byte_test`, `size_test`: Listing 2's template at `byte` and at `size_t`.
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
image, under exactly the hypotheses of `Templates.values`. -/
theorem machine_image (T : Tgt S St) (NF : NormalForms T dsT)
    (agrees : ∀ φ vs v, St.op φ vs = some v → T.nf (T.cl φ (fun j => T.img (vs j))) = T.img v)
    (hpre : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ds[i]? = some (lift d))
    (hcl : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ClosedT (· < dsT.length) d.body)
    {t : Tree S 0} (ht : ClosedT (· < dsT.length) t) {F : Frame 0} {σ σ' : Store St} {v : St.Val}
    (r : X St M ds F σ (.ex t) (.val v) σ') : T.nf (image T .own Fin.elim0 t) = T.img v :=
  (adequacy T dsT NF agrees (eval_of_xT hpre hcl r ht Fin.elim0 (fun i => i.elim0))).2.1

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
  fun _ m => if h : 0 < m then .form (S := sig) φ (fun _ => .param ⟨0, h⟩) else blit 0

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

end Jlt.Generic
