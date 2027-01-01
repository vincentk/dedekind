import Jlt.Member

/-!
# Composition of segments of a program

A *module* here is a segment of the items of a program, and a module graph in
import order is their concatenation `p.cat q` (the items of `p`, then those of
`q`).  Visibility is modelled only as far as each statement says: the rules of
`Jlt.Featherweight` read the declarations of a program as a list, typing each
item among the declarations before it (`ItemsOK`) and evaluating among a list
`P` that the judgement names (`Eval P`); nothing here models an export list.

* `admitted_cat` (overlap allowed) and `admitted_cat_disjoint` (no overlap):
  when the concatenation of an admitted `p` and a segment `q` is admitted.
  The rows `unique` and `oneType` follow from those of the parts; the rows
  read item by item (`ok`, `sat`, `req`, ...) are those of `q` after `p`; the
  rows `coherent` and `oneBest` do **not** follow from those of the parts,
  even with disjoint names (`c1_false`): a segment that
  declares a new type opens the upstream templates at that type.  They are
  asked of each part, evaluated among the union (`CoherentIn`).
* `upstream_value`, `upstream_tests` (upstream is closed): in an admitted
  concatenation, an expression typed among the declarations of `p` has among
  those of `p.cat q` exactly the value it has among those of `p`; each test
  of `p` the value it has among the declarations before it.
* `hidden_value` (hiding): in an admitted program, an expression typed and
  evaluated among any sub-list `V` of its declarations (the visible ones) has
  among all of them exactly that value.
-/

set_option autoImplicit false

namespace Jlt.Compose

open Jlt.Featherweight

variable {S : Atoms}

/-! ## Segments -/

/-- The program of the items of `p`, then those of `q`: `q` imports `p`. -/
def _root_.Jlt.Featherweight.Program.cat (p q : Program S) : Program S := ⟨p.items ++ q.items⟩

theorem decls_append : ∀ (a b : List (Item S)), Item.decls (a ++ b) = Item.decls a ++ Item.decls b
  | [], _ => rfl
  | .decl d :: a, b => by simp [Item.decls, decls_append a b]
  | .test _ :: a, b => by simp [Item.decls, decls_append a b]

theorem tests_append : ∀ (a b : List (Item S)), Item.tests (a ++ b) = Item.tests a ++ Item.tests b
  | [], _ => rfl
  | .decl _ :: a, b => by simp [Item.tests, tests_append a b]
  | .test t :: a, b => by simp [Item.tests, tests_append a b]

theorem cat_decls (p q : Program S) : (p.cat q).decls = p.decls ++ q.decls :=
  decls_append p.items q.items

theorem itemsOK_append : ∀ (a b : List (Item S)) (pre : List (Decl S)),
    ItemsOK pre (a ++ b) ↔ ItemsOK pre a ∧ ItemsOK (pre ++ Item.decls a) b
  | [], _, _ => by simp [ItemsOK, Item.decls]
  | .decl d :: a, b, pre => by
    simp only [List.cons_append, ItemsOK, Item.decls, itemsOK_append a b (pre ++ [d]),
      List.append_assoc, List.nil_append, and_assoc]
  | .test t :: a, b, pre => by
    simp only [List.cons_append, ItemsOK, Item.decls, itemsOK_append a b pre, and_assoc]

theorem itemsSat_append : ∀ (a b : List (Item S)) (pre : List (Decl S)),
    ItemsSat pre (a ++ b) ↔ ItemsSat pre a ∧ ItemsSat (pre ++ Item.decls a) b
  | [], _, _ => by simp [ItemsSat, Item.decls]
  | .decl d :: a, b, pre => by
    simp only [List.cons_append, ItemsSat, Item.decls, itemsSat_append a b (pre ++ [d]),
      List.append_assoc, List.nil_append, and_assoc]
  | .test t :: a, b, pre => by
    simp only [List.cons_append, ItemsSat, Item.decls, itemsSat_append a b pre, and_assoc]

theorem itemsReq_append : ∀ (a b : List (Item S)) (pre : List (Decl S)),
    ItemsReq pre (a ++ b) ↔ ItemsReq pre a ∧ ItemsReq (pre ++ Item.decls a) b
  | [], _, _ => by simp [ItemsReq, Item.decls]
  | .decl d :: a, b, pre => by
    simp only [List.cons_append, ItemsReq, Item.decls, itemsReq_append a b (pre ++ [d]),
      List.append_assoc, List.nil_append, and_assoc]
  | .test t :: a, b, pre => by
    simp only [List.cons_append, ItemsReq, Item.decls, itemsReq_append a b pre]

/-! ## The name-level rows of a union -/

/-- No struct and no concept of `Q` has the name of one of `P` (C++ forbids
defining either twice, [basic.def.odr]/2). -/
structure TypesApart (P Q : List (Decl S)) : Prop where
  struct : ∀ {h h' : Option (Header S)} {O : Name} {fs fs' : List (Ty S × Name)}
    {c c' : Option (CallOp S)}, Decl.struct h O fs c ∈ P → Decl.struct h' O fs' c' ∈ Q → False
  concept : ∀ {αs αs' : List Name} {C : Name} {Qs Qs' : List (Constr S)},
    Decl.concept αs C Qs ∈ P → Decl.concept αs' C Qs' ∈ Q → False

/-- No function or function template of `Q` has the name of one of `P`. -/
def FunsApart (P Q : List (Decl S)) : Prop :=
  ∀ d ∈ P, ∀ e ∈ Q, ∀ f, d.fname = some f → e.fname ≠ some f

theorem unique_append {P Q : List (Decl S)} (hP : Unique3 P) (hQ : Unique3 Q)
    (hA : TypesApart P Q) : Unique3 (P ++ Q) where
  struct h1 h2 := by
    rcases List.mem_append.1 h1 with h1 | h1 <;> rcases List.mem_append.1 h2 with h2 | h2
    · exact hP.struct h1 h2
    · exact (hA.struct h1 h2).elim
    · exact (hA.struct h2 h1).elim
    · exact hQ.struct h1 h2
  concept h1 h2 := by
    rcases List.mem_append.1 h1 with h1 | h1 <;> rcases List.mem_append.1 h2 with h2 | h2
    · exact hP.concept h1 h2
    · exact (hA.concept h1 h2).elim
    · exact (hA.concept h2 h1).elim
    · exact hQ.concept h1 h2

theorem returns_append {P Q : List (Decl S)} {f : Name} {ts : List (Ty S)} {τ : Ty S} :
    Returns (P ++ Q) f ts τ → Returns P f ts τ ∨ Returns Q f ts τ
  | .inl ⟨ps, B, hm, h⟩ => (List.mem_append.1 hm).elim (fun hm => .inl (.inl ⟨ps, B, hm, h⟩))
      (fun hm => .inr (.inl ⟨ps, B, hm, h⟩))
  | .inr ⟨αs, Qs, τ₀, ps, B, σs, hm, h⟩ => (List.mem_append.1 hm).elim
      (fun hm => .inl (.inr ⟨αs, Qs, τ₀, ps, B, σs, hm, h⟩))
      (fun hm => .inr (.inr ⟨αs, Qs, τ₀, ps, B, σs, hm, h⟩))

theorem returns_fname {P : List (Decl S)} {f : Name} {ts : List (Ty S)} {τ : Ty S} :
    Returns P f ts τ → ∃ d ∈ P, d.fname = some f
  | .inl ⟨_, _, hm, _⟩ => ⟨_, hm, rfl⟩
  | .inr ⟨_, _, _, _, _, _, hm, _⟩ => ⟨_, hm, rfl⟩

/-- Clause 2b on result types across two segments: a definition of `P` and
one of `Q` that accept the same argument types give the same result type. -/
def OneTypeAcross (P Q : List (Decl S)) : Prop :=
  ∀ {f : Name} {ts : List (Ty S)} {τ₁ τ₂ : Ty S}, Returns P f ts τ₁ → Returns Q f ts τ₂ → τ₁ = τ₂

theorem oneType_append {P Q : List (Decl S)} (hP : OneType P) (hQ : OneType Q)
    (hX : OneTypeAcross P Q) : OneType (P ++ Q) := fun h1 h2 => by
  rcases returns_append h1 with h1 | h1 <;> rcases returns_append h2 with h2 | h2
  · exact hP h1 h2
  · exact hX h1 h2
  · exact (hX h2 h1).symm
  · exact hQ h1 h2

theorem oneTypeAcross_of_apart {P Q : List (Decl S)} (hF : FunsApart P Q) : OneTypeAcross P Q :=
  fun h1 h2 => by
    obtain ⟨d, hd, hf⟩ := returns_fname h1
    obtain ⟨e, he, hf'⟩ := returns_fname h2
    exact (hF d hd e he _ hf hf').elim

theorem picks_append {P Q : List (Decl S)} {f : Name} {ts : List (Ty S)} {ps : List (Param S)}
    {B : Body S} : Picks (P ++ Q) f ts ps B → Picks P f ts ps B ∨ Picks Q f ts ps B
  | .inl ⟨τ, hm, h⟩ => (List.mem_append.1 hm).elim (fun hm => .inl (.inl ⟨τ, hm, h⟩))
      (fun hm => .inr (.inl ⟨τ, hm, h⟩))
  | .inr ⟨h, τ₀, ps₀, B₀, σs, τ, hm, hi, hts⟩ => (List.mem_append.1 hm).elim
      (fun hm => .inl (.inr ⟨h, τ₀, ps₀, B₀, σs, τ, hm, hi, hts⟩))
      (fun hm => .inr (.inr ⟨h, τ₀, ps₀, B₀, σs, τ, hm, hi, hts⟩))

theorem picks_fname {P : List (Decl S)} {f : Name} {ts : List (Ty S)} {ps : List (Param S)}
    {B : Body S} : Picks P f ts ps B → ∃ d ∈ P, d.fname = some f
  | .inl ⟨_, hm, _⟩ => ⟨_, hm, rfl⟩
  | .inr ⟨_, _, _, _, _, _, hm, _, _⟩ => ⟨_, hm, rfl⟩

/-- Clause 2b for the definitions `D`, with the values and the bodies read
among the declarations `E`: `Coherent P` is `CoherentIn P P`. -/
def CoherentIn (D E : List (Decl S)) : Prop :=
  ∀ {f : Name} {ts : List (Ty S)} {ps₁ : List (Param S)} {B₁ : Body S} {ps₂ : List (Param S)}
    {B₂ : Body S} {vs : List (Value S)} {v₁ v₂ : Value S},
    Picks D f ts ps₁ B₁ → Picks D f ts ps₂ B₂ → (ps₁, B₁) ≠ (ps₂, B₂) → VTys E vs ts →
    EBody E (bindParams ps₁ vs) B₁ v₁ → EBody E (bindParams ps₂ vs) B₂ v₂ → v₁ = v₂

/-- Clause 2b across two segments: a definition of `D` and one of `D'`, read
among `E`. -/
def CoherentAcross (D D' E : List (Decl S)) : Prop :=
  ∀ {f : Name} {ts : List (Ty S)} {ps₁ : List (Param S)} {B₁ : Body S} {ps₂ : List (Param S)}
    {B₂ : Body S} {vs : List (Value S)} {v₁ v₂ : Value S},
    Picks D f ts ps₁ B₁ → Picks D' f ts ps₂ B₂ → (ps₁, B₁) ≠ (ps₂, B₂) → VTys E vs ts →
    EBody E (bindParams ps₁ vs) B₁ v₁ → EBody E (bindParams ps₂ vs) B₂ v₂ → v₁ = v₂

theorem coherent_iff (P : List (Decl S)) : Coherent P ↔ CoherentIn P P := Iff.rfl

theorem coherent_append {P Q : List (Decl S)} (hP : CoherentIn P (P ++ Q))
    (hQ : CoherentIn Q (P ++ Q)) (hX : CoherentAcross P Q (P ++ Q)) : Coherent (P ++ Q) :=
  fun h1 h2 hne hvs hb1 hb2 => by
    rcases picks_append h1 with h1 | h1 <;> rcases picks_append h2 with h2 | h2
    · exact hP h1 h2 hne hvs hb1 hb2
    · exact hX h1 h2 hne hvs hb1 hb2
    · exact (hX h2 h1 (Ne.symm hne) hvs hb2 hb1).symm
    · exact hQ h1 h2 hne hvs hb1 hb2

theorem coherentAcross_of_apart {P Q E : List (Decl S)} (hF : FunsApart P Q) :
    CoherentAcross P Q E := fun h1 h2 _ _ _ _ => by
  obtain ⟨d, hd, hf⟩ := picks_fname h1
  obtain ⟨e, he, hf'⟩ := picks_fname h2
  exact (hF d hd e he _ hf hf').elim

/-! ## (C2), (C1): an admitted concatenation -/

/-- **(C2) Composition, with overlap.**  `p` is admitted, and `q`, after it:
its items are ok and meet the per-declaration rows among the declarations
before them (those of `p`, then of `q`); its structs and concepts are new
(`TypesApart`) and defined once; its definitions meet clause 2b on result
types among themselves and with those of `p` (`OneTypeAcross`, which a
definition of `q` of a name of `p` must meet); the rows that read the union
are asked of the union: `oneReq`, `oneBest` at a ranking `R'`, and
coherence, of each part and across the parts, with values and bodies read
among the union (`CoherentIn`, `CoherentAcross`), and at a converted
argument in the union (`CoherentSq`).  Then `p.cat q` is
admitted. -/
theorem admitted_cat (p q : Program S) {R : Ranking p.decls} (hp : p.admitted R)
    (R' : Ranking (p.cat q).decls)
    (hok : ItemsOK p.decls q.items)
    (hcond : ∀ d ∈ q.decls, d.Cond) (hguard : ∀ t ∈ Item.tests q.items, t.Guarded [])
    (hfresh : ∀ d ∈ q.decls, d.Fresh) (hsat : ItemsSat p.decls q.items)
    (hded : ∀ d ∈ q.decls, d.Deducible) (hreq : ItemsReq p.decls q.items)
    (hnoSelf : NoSelfReq q.decls)
    (hU : Unique3 q.decls) (hT : TypesApart p.decls q.decls)
    (hOT : OneType q.decls) (hOTx : OneTypeAcross p.decls q.decls)
    (hoR : ∀ d ∈ p.decls ++ q.decls, ∀ h, d.header = some h → OneReq (p.decls ++ q.decls) h.reqs)
    (hOB : OneBest R')
    (hCp : CoherentIn p.decls (p.decls ++ q.decls)) (hCq : CoherentIn q.decls (p.decls ++ q.decls))
    (hCx : CoherentAcross p.decls q.decls (p.decls ++ q.decls))
    (hCc : CoherentSq (p.decls ++ q.decls)) :
    (p.cat q).admitted R' := by
  have hd := cat_decls p q
  have hpd : Item.decls p.items = p.decls := rfl
  have hmem : ∀ {X : Decl S → Prop}, (∀ d ∈ p.decls, X d) → (∀ d ∈ q.decls, X d) →
      ∀ d ∈ (p.cat q).decls, X d := fun h1 h2 d hd' => by
    rw [hd] at hd'
    exact (List.mem_append.1 hd').elim (h1 d) (h2 d)
  refine
    { ok := ?_, cond := hmem hp.cond hcond, guarded := ?_, fresh := hmem hp.fresh hfresh,
      sat := ?_, deducible := hmem hp.deducible hded, req := ?_,
      noSelf := hmem hp.noSelf hnoSelf, unique := ?_, oneBest := hOB, oneType := ?_,
      oneReq := ?_, coherent := ?_, coherentSq := ?_ }
  · show ItemsOK [] (p.items ++ q.items)
    rw [itemsOK_append]; exact ⟨hp.ok, by simpa [hpd] using hok⟩
  · show ∀ t ∈ Item.tests (p.items ++ q.items), t.Guarded []
    rw [tests_append]; intro t ht
    exact (List.mem_append.1 ht).elim (hp.guarded t) (hguard t)
  · show ItemsSat [] (p.items ++ q.items)
    rw [itemsSat_append]; exact ⟨hp.sat, by simpa [hpd] using hsat⟩
  · show ItemsReq [] (p.items ++ q.items)
    rw [itemsReq_append]; exact ⟨hp.req, by simpa [hpd] using hreq⟩
  · rw [hd]; exact unique_append hp.unique hU hT
  · rw [hd]; exact oneType_append hp.oneType hOT hOTx
  · rw [hd]; exact hoR
  · rw [hd]; exact coherent_append hCp hCq hCx
  · rw [hd]; exact hCc

/-- **(C1) Composition, no overlap.**  As `admitted_cat`, where no function
of `q` has the name of one of `p` (`FunsApart`): the rows across the parts
hold by themselves, and clause 2b on result types of the union is that of
the parts.  Coherence and `oneBest` are still asked of the union (see
`c1_false`). -/
theorem admitted_cat_disjoint (p q : Program S) {R : Ranking p.decls} (hp : p.admitted R)
    (R' : Ranking (p.cat q).decls)
    (hok : ItemsOK p.decls q.items)
    (hcond : ∀ d ∈ q.decls, d.Cond) (hguard : ∀ t ∈ Item.tests q.items, t.Guarded [])
    (hfresh : ∀ d ∈ q.decls, d.Fresh) (hsat : ItemsSat p.decls q.items)
    (hded : ∀ d ∈ q.decls, d.Deducible) (hreq : ItemsReq p.decls q.items)
    (hnoSelf : NoSelfReq q.decls)
    (hU : Unique3 q.decls) (hT : TypesApart p.decls q.decls) (hF : FunsApart p.decls q.decls)
    (hOT : OneType q.decls)
    (hoR : ∀ d ∈ p.decls ++ q.decls, ∀ h, d.header = some h → OneReq (p.decls ++ q.decls) h.reqs)
    (hOB : OneBest R')
    (hCp : CoherentIn p.decls (p.decls ++ q.decls)) (hCq : CoherentIn q.decls (p.decls ++ q.decls))
    (hCc : CoherentSq (p.decls ++ q.decls)) :
    (p.cat q).admitted R' :=
  admitted_cat p q hp R' hok hcond hguard hfresh hsat hded hreq hnoSelf hU hT hOT
    (oneTypeAcross_of_apart hF) hoR hOB hCp hCq (coherentAcross_of_apart hF) hCc

/-! ## (C4), (C3): values among fewer declarations -/

/-- An expression typed under no constraint among declarations `V` of an
admitted program has exactly one value among all its declarations. -/
theorem one_value {p : Program S} {R : Ranking p.decls} (had : p.admitted R)
    {V : List (Decl S)} (hsub : ∀ d, d ∈ V → d ∈ p.decls)
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} (ht : Typed V [] Γ e τ)
    {η : Env S} (hA : Agree p.decls η Γ) (hg : e.Guarded []) :
    ∃ v, Eval p.decls η e v ∧ ∀ v', Eval p.decls η e v' → v' = v := by
  have H := program_hyp p had
  have HV : Hyp p.decls V := ⟨hsub, H.uniq, H.coh, H.wf, fun d h => H.total d (hsub d h)⟩
  obtain ⟨v, hv, _, hu⟩ := prog3_e HV (Δ := []) (θ := []) (fun _ h => by cases h)
    (fun _ h => by cases h) ht (by rw [substC_nil]; exact hA) hg (gok3_nil _ _ _)
  rw [Expr.subst_nil] at hv hu
  exact ⟨v, hv, hu⟩

/-- **(C4) Hiding.**  In an admitted program, let `V` be any sub-list of its
declarations (the visible ones; no closure is asked).  An expression typed
under no constraint among `V`, at values `η` of its variables typed among
`V`, that has a value `v` among `V`, has among all the declarations the
value `v` and no other.  A hidden definition, however specialised, changes no
value: `Coherent` is asked of every two definitions of a name, whether or not
their constraints hold, and `OneType` of their result types. -/
theorem hidden_value {p : Program S} {R : Ranking p.decls} (had : p.admitted R)
    {V : List (Decl S)} (hsub : ∀ d, d ∈ V → d ∈ p.decls)
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} (ht : Typed V [] Γ e τ)
    {η : Env S} (hA : Agree V η Γ) (hg : e.Guarded []) {v : Value S} (hv : Eval V η e v) :
    ∀ v', Eval p.decls η e v' ↔ v' = v := by
  have hA' : Agree p.decls η Γ := fun x τ h => by
    obtain ⟨w, hw, hwt⟩ := hA x τ h
    exact ⟨w, hw, VTy.mono hsub hwt⟩
  obtain ⟨w, _, hu⟩ := one_value had hsub ht hA' hg
  have hvw := hu _ (Eval.mono hsub hv)
  intro v'
  constructor
  · intro h; rw [hu _ h, hvw]
  · rintro rfl; exact Eval.mono hsub hv

/-- **(C3) Upstream is closed.**  If `p` and `p.cat q` are admitted, an
expression typed under no constraint among the declarations of `p` has among
those of `p.cat q` exactly the values it has among those of `p`, whatever
`q` declares (overloads of the names of `p` included). -/
theorem upstream_value {p q : Program S} {R : Ranking p.decls} {R' : Ranking (p.cat q).decls}
    (hp : p.admitted R) (hpq : (p.cat q).admitted R')
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} (ht : Typed p.decls [] Γ e τ)
    {η : Env S} (hA : Agree p.decls η Γ) (hg : e.Guarded []) :
    ∀ v, Eval p.decls η e v ↔ Eval (p.cat q).decls η e v := by
  have hsub : ∀ d, d ∈ p.decls → d ∈ (p.cat q).decls := fun d h => by
    rw [cat_decls]; exact List.mem_append_left _ h
  obtain ⟨v₀, hv₀, _⟩ := one_value hp (fun _ h => h) ht hA hg
  intro v
  rw [hidden_value hpq hsub ht hA hg hv₀ v]
  constructor
  · intro h
    obtain ⟨_, _, hu⟩ := one_value hp (fun _ h => h) ht hA hg
    rw [hu _ h, hu _ hv₀]
  · rintro rfl; exact hv₀

/-- Each test, among the declarations `pre` before it, has the values it has
among `Pf`. -/
def TestsAgree (Pf : List (Decl S)) : List (Decl S) → List (Item S) → Prop
  | _, [] => True
  | pre, .decl d :: is => TestsAgree Pf (pre ++ [d]) is
  | pre, .test t :: is => (∀ v, Eval pre [] t v ↔ Eval Pf [] t v) ∧ TestsAgree Pf pre is

theorem testsAgree_append (Pf : List (Decl S)) :
    ∀ (a b : List (Item S)) (pre : List (Decl S)),
    TestsAgree Pf pre (a ++ b) → TestsAgree Pf pre a
  | [], _, _, _ => trivial
  | .decl d :: a, b, pre, h => testsAgree_append Pf a b (pre ++ [d]) h
  | .test _ :: a, b, pre, h => ⟨h.1, testsAgree_append Pf a b pre h.2⟩

theorem items_agree (p : Program S) {R : Ranking p.decls} (had : p.admitted R) :
    ∀ (is : List (Item S)) (pre : List (Decl S)), (∀ d, d ∈ pre ++ Item.decls is → d ∈ p.decls) →
      ItemsOK pre is → ItemsBool pre is → (∀ t ∈ Item.tests is, t.Guarded []) →
      TestsAgree p.decls pre is
  | [], _, _, _, _, _ => trivial
  | .decl d :: is, pre, hs, hok, hb, hg =>
    items_agree p had is (pre ++ [d]) (by simpa [Item.decls] using hs) hok.2 hb
      (by simpa [Item.tests] using hg)
  | .test t :: is, pre, hs, hok, hb, hg => by
    simp only [Item.decls, Item.tests] at hs hg
    have hsub : ∀ d, d ∈ pre → d ∈ p.decls := fun d h => hs d (List.mem_append_left _ h)
    obtain ⟨⟨c, hc, _, hu⟩, hb'⟩ := hb
    refine ⟨fun v => ?_, items_agree p had is pre hs hok.2 hb'
      (fun t' h => hg t' (List.mem_cons_of_mem _ h))⟩
    have := hidden_value had hsub hok.1 (agree_nil _ _) (hg t (List.mem_cons_self ..)) hc
    rw [this v]
    exact ⟨hu v, fun h => h ▸ hc⟩

/-- In an admitted program each test, among the declarations before it, has
the values it has among all of them. -/
theorem tests_agree (p : Program S) {R : Ranking p.decls} (had : p.admitted R) :
    TestsAgree p.decls [] p.items :=
  items_agree p had p.items [] (by simp [Program.decls]) had.ok (tests_boolean p had) had.guarded

/-- **(C3) for the tests.**  If `p.cat q` is admitted, each test of `p`,
among the declarations before it (the same in `p` and in `p.cat q`), has the
values it has among all the declarations of `p.cat q`; and if `p` is
admitted, among all those of `p`. -/
theorem upstream_tests {p q : Program S} {R : Ranking p.decls} {R' : Ranking (p.cat q).decls}
    (hp : p.admitted R) (hpq : (p.cat q).admitted R') :
    TestsAgree (p.cat q).decls [] p.items ∧ TestsAgree p.decls [] p.items :=
  ⟨testsAgree_append _ p.items q.items [] (tests_agree (p.cat q) hpq), tests_agree p hp⟩

/-! ## (C1) as first stated is false: coherence is not compositional

```cpp
// p
template <typename T> requires requires(T a) { { a() } -> same_as<unsigned>; }
constexpr unsigned f(T x) { return x(); }
template <typename T> requires requires(T a) { { a() } -> convertible_to<unsigned>; }
constexpr unsigned f(T x) { return 0u; }
// q
struct X { constexpr unsigned operator()() const { return 1u; } };
```
`p` is admitted (`Counter.p_admitted`): among its declarations no type has a
call operator, so the body `x()` has no value and clause 2b holds
vacuously, and no call of `f` has a viable candidate.  `q` after `p` is ok, no
name is shared, and `q` alone meets `unique`, `coherent`, `oneBest` and
`oneType`.  In `p.cat q` both templates apply at `X` and give `1u` and `0u`,
so the union is not coherent and not admitted at any ranking
(`c1_false`): a segment that declares a new type opens the upstream templates
at it. -/

namespace Counter

open Jlt.Featherweight.Listings

def rqA : Constr S4 := .requires [val (tv "T") "a"] [⟨.ocall (tv "T") (var "a") [], .sameAs, tUint⟩]
def rqB : Constr S4 :=
  .requires [val (tv "T") "a"] [⟨.ocall (tv "T") (var "a") [], .convertibleTo, tUint⟩]
def gA : Decl S4 :=
  .func (some ⟨["T"], [rqA]⟩) tUint "f" [val (tv "T") "x"] (.ret (.ocall (tv "T") (var "x") []))
def gB : Decl S4 := .func (some ⟨["T"], [rqB]⟩) tUint "f" [val (tv "T") "x"] (.ret (u32 0))
def xD : Decl S4 := .struct none "X" [] (some ⟨tUint, [], .ret (u32 1)⟩)
abbrev progP : Program S4 := ⟨[.decl gA, .decl gB]⟩
abbrev progQ : Program S4 := ⟨[.decl xD]⟩
abbrev pD : List (Decl S4) := [gA, gB]

theorem gA_body :
    Typed [] [rqA] (ctx [val (tv "T") "x"]) (.ocall (tv "T") (var "x") []) tUint :=
  Typed.T_Req (ps := [val (tv "T") "a"]) (rs := [⟨.ocall (tv "T") (var "a") [], .sameAs, tUint⟩])
    (es := [var "x"]) (Names.here (by simp [rqA])) (by mem) (by ft) rfl

theorem p_ok : progP.ok := by
  have := gA_body
  items
  · simp only [gA, rqA]; ft
  · simp only [gB, rqB]; ft

/-- In `p`, no struct: no call of an object is typed under no constraint. -/
theorem no_ocall {Γ : Ctx S4} {σ : Ty S4} {e : Expr S4} {es : List (Expr S4)} {τ : Ty S4}
    (h : Typed pD [] Γ (.ocall σ e es) τ) : False := by
  cases h with
  | T_Req hN => exact names_nil hN
  | T_Conv hN => exact names_nil hN
  | T_Obj _ hm => simp [gA, gB] at hm
  | T_ObjUse _ hm => simp [gA, gB] at hm

theorem not_viable {f : Name} {ts : List (Ty S4)} {c : Cand S4} : ¬ Viable pD f ts c := by
  rintro ⟨hm, ⟨τ, ps, B, he, _, _⟩ | ⟨h, τ, ps, B, he, _, hE, _⟩⟩
  · rw [he] at hm; simp [gA, gB] at hm
  · rw [he] at hm
    simp only [List.mem_cons, List.not_mem_nil, or_false, gA, gB, Decl.func.injEq,
      Option.some.injEq] at hm
    rcases hm with ⟨rfl, -⟩ | ⟨rfl, -⟩
    · simp only [rqA, List.map, Constr.subst, Req.subst] at hE
      cases hE with
      | cons hQ _ =>
        cases hQ with
        | Q_Named hN => exact names_nil hN
        | Q_Req hR => cases hR with | cons ht _ => exact no_ocall ht
    · simp only [rqB, List.map, Constr.subst, Req.subst] at hE
      cases hE with
      | cons hQ _ =>
        cases hQ with
        | Q_Named hN => exact names_nil hN
        | Q_Req hR => cases hR with | conv ht _ _ => exact no_ocall ht

theorem oneBest_p : OneBest (funFirst progP.decls) := fun _ _ ⟨_, hc⟩ => (not_viable hc).elim

theorem returns_p {f : Name} {ts : List (Ty S4)} {τ : Ty S4} (h : Returns pD f ts τ) :
    τ = tUint := by
  rcases h with ⟨_, _, hm, _⟩ | ⟨_, _, _, _, _, _, hm, _, _, rfl⟩
  · simp [gA, gB] at hm
  · simp [gA, gB] at hm
    rcases hm with h | h <;> simp [h.2.1, Ty.subst]

theorem oneType_p : OneType pD := fun h1 h2 => (returns_p h1).trans (returns_p h2).symm

theorem names_here {Δ : List (Constr S4)} {Q : Constr S4} (h : Names pD Δ Q) : Q ∈ Δ := by
  cases h with
  | here h => exact h
  | unfold _ hc => simp [gA, gB] at hc

theorem req_A {ps : List (Param S4)} {rs : List (Req S4)} {r : Expr S4} {τ : Ty S4}
    (hN : Names pD [rqA] (.requires ps rs)) (hr : (⟨r, .sameAs, τ⟩ : Req S4) ∈ rs) :
    r = .ocall (tv "T") (var "a") [] ∧ τ = tUint := by
  have h := names_here hN
  simp only [rqA, List.mem_cons, List.not_mem_nil, or_false, Constr.requires.injEq] at h
  obtain ⟨-, rfl⟩ := h
  simp only [List.mem_cons, List.not_mem_nil, or_false, Req.mk.injEq] at hr
  exact ⟨hr.1, hr.2.2⟩

theorem req_B {ps : List (Param S4)} {rs : List (Req S4)} {r : Expr S4} {τ : Ty S4}
    (hN : Names pD [rqB] (.requires ps rs)) (hr : (⟨r, .sameAs, τ⟩ : Req S4) ∈ rs) : False := by
  have h := names_here hN
  simp only [rqB, List.mem_cons, List.not_mem_nil, or_false, Constr.requires.injEq] at h
  obtain ⟨-, rfl⟩ := h
  simp at hr

theorem objReturns_p {σ : Ty S4} {ts : List (Ty S4)} {τ : Ty S4} (h : ObjReturns pD σ ts τ) :
    False := by
  rcases h with ⟨_, _, _, _, _, hm, _⟩ | ⟨_, _, _, _, _, _, _, _, _, hm, _⟩ <;> simp [gA, gB] at hm

theorem oneReq_p : ∀ d ∈ pD, ∀ h, d.header = some h → OneReq pD h.reqs := by
  intro d hd h hh
  simp only [List.mem_cons, List.not_mem_nil, or_false] at hd
  rcases hd with rfl | rfl <;> simp only [gA, gB, Decl.header, Option.some.injEq] at hh <;> subst hh
  · refine ⟨?_, ?_, ?_, ?_, ?_⟩
    · intro _ _ _ _ _ _ _ _ hN hr hN' hr' _ _ _ _
      exact (req_A hN hr).2.trans (req_A hN' hr').2.symm
    · intro _ _ _ _ _ _ _ hN hr _ _; exact nomatch (req_A hN hr).1
    · intro _ _ _ _ _ _ _ _ _ hN hr _ _; exact nomatch (req_A hN hr).1
    · intro _ _ _ _ _ _ _ hN hr _; exact nomatch (req_A hN hr).1
    · intro _ _ _ _ _ _ _ _ _ _ _ ho; exact (objReturns_p ho).elim
  · refine ⟨?_, ?_, ?_, ?_, ?_⟩
    · intro _ _ _ _ _ _ _ _ hN hr _ _ _ _ _ _; exact (req_B hN hr).elim
    · intro _ _ _ _ _ _ _ hN hr _ _; exact (req_B hN hr).elim
    · intro _ _ _ _ _ _ _ _ _ hN hr _ _; exact (req_B hN hr).elim
    · intro _ _ _ _ _ _ _ hN hr _; exact (req_B hN hr).elim
    · intro _ _ _ _ _ _ _ _ _ _ _ ho; exact (objReturns_p ho).elim

theorem picks_p {f : Name} {ts : List (Ty S4)} {ps : List (Param S4)} {B : Body S4}
    (h : Picks pD f ts ps B) : (∃ σ, B = .ret (.ocall σ (var "x") [])) ∨ B = .ret (u32 0) := by
  rcases h with ⟨τ, hm, _⟩ | ⟨h, τ₀, ps₀, B₀, σs, τ, hm, hi, _⟩
  · simp [gA, gB] at hm
  · simp only [List.mem_cons, List.not_mem_nil, or_false, gA, gB, Decl.func.injEq,
      Option.some.injEq] at hm
    rcases hm with ⟨rfl, rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl, rfl⟩
    · simp only [Decl.inst] at hi
      split at hi
      · simp only [Decl.subst, Body.subst, Expr.subst, Expr.substL, Option.some.injEq,
          Decl.func.injEq] at hi
        exact .inl ⟨_, hi.2.2.2.2.symm⟩
      · exact nomatch hi
    · simp only [Decl.inst] at hi
      split at hi
      · simp only [Decl.subst, Body.subst, Expr.subst, Option.some.injEq,
          Decl.func.injEq] at hi
        exact .inr hi.2.2.2.2.symm
      · exact nomatch hi

theorem no_obj {η : Env S4} {σ : Ty S4} {v : Value S4} :
    ¬ EBody pD η (.ret (.ocall σ (var "x") [])) v := by
  intro h
  cases h with
  | E_Return he =>
    cases he with
    | E_Obj _ hm => simp [gA, gB] at hm
    | E_ObjUse _ hm => simp [gA, gB] at hm

theorem const_val {P : List (Decl S4)} {η : Env S4} {v : Value S4} (n : Nat)
    (h : EBody P η (.ret (u32 n)) v) : v = .atom (.uint (BitVec.ofNat 32 n)) := by
  cases h with
  | E_Return he => cases he; rfl

theorem coherent_p : Coherent pD := fun h1 h2 _ _ hb1 hb2 => by
  rcases picks_p h1 with ⟨σ, rfl⟩ | rfl
  · exact (no_obj hb1).elim
  rcases picks_p h2 with ⟨σ, rfl⟩ | rfl
  · exact (no_obj hb2).elim
  rw [const_val 0 hb1, const_val 0 hb2]

theorem unique_p : Unique3 pD :=
  ⟨fun h1 _ => by simp [gA, gB] at h1, fun h1 _ => by simp [gA, gB] at h1⟩

/-- `p` is admitted. -/
theorem p_admitted : progP.admitted (funFirst progP.decls) := by
  refine ⟨p_ok, ?_, fa_nil, ?_, ?_, ?_, ?_, noSelf_of_check rfl, unique_p, oneBest_p, oneType_p,
    oneReq_p, coherent_p,
    coherentSq_of_shape (oneShape_of_check rfl)⟩
  · simp [Program.decls, Item.decls, Decl.Cond, Body.Cond, Expr.Guarded, Expr.GuardedL, gA, gB]
  · simp [Program.decls, Item.decls, Decl.Fresh, Body.Fresh, gA, gB]
  · simp [ItemsSat, Decl.Sat, Body.Sat, Expr.Sat, Expr.SatL, gA, gB]
  · simp [Program.decls, Item.decls, Decl.Deducible, Ty.Occurs, gA, gB]
  · simp [ItemsReq, Decl.reqCalls, Decl.fname, Constr.reqCalls, rqA, rqB, gA, gB]

/-- `q` after `p`: ok, and the per-declaration rows. -/
theorem q_ok : ItemsOK progP.decls progQ.items := by
  simp only [ItemsOK, and_true, xD]; ft

theorem coherent_q : Coherent progQ.decls := fun h1 _ _ _ _ _ => by
  rcases h1 with ⟨τ, hm, _⟩ | ⟨h, τ₀, ps₀, B₀, σs, τ, hm, _, _⟩ <;>
    simp [Program.decls, Item.decls, xD] at hm

theorem oneType_q : OneType progQ.decls := fun h1 _ => by
  rcases h1 with ⟨_, _, hm, _⟩ | ⟨_, _, _, _, _, _, hm, _⟩ <;>
    simp [Program.decls, Item.decls, xD] at hm

theorem oneBest_q : OneBest (funFirst progQ.decls) := fun _ _ ⟨_, hm, h⟩ => by
  rcases h with ⟨_, _, _, he, _⟩ | ⟨_, _, _, _, he, _⟩ <;> rw [he] at hm <;>
    simp [Program.decls, Item.decls, xD] at hm

theorem unique_q : Unique3 progQ.decls :=
  ⟨fun h1 h2 => by simp [Program.decls, Item.decls, xD] at h1 h2; simp_all,
   fun h1 _ => by simp [Program.decls, Item.decls, xD] at h1⟩

theorem apart_types : TypesApart progP.decls progQ.decls :=
  ⟨fun h1 _ => by simp [Program.decls, Item.decls, gA, gB] at h1,
   fun h1 _ => by simp [Program.decls, Item.decls, gA, gB] at h1⟩

theorem apart_funs : FunsApart progP.decls progQ.decls := fun _ _ e he _ _ => by
  simp only [Program.decls, Item.decls, List.mem_cons, List.not_mem_nil, or_false] at he
  subst he; simp [xD, Decl.fname]

theorem not_coherent : ¬ Coherent (progP.cat progQ).decls := by
  intro hC
  have hX : Decl.struct none "X" [] (some ⟨tUint, [], .ret (u32 1)⟩) ∈ (progP.cat progQ).decls := by
    simp [Program.cat, Program.decls, Item.decls, xD]
  have pA : Picks (progP.cat progQ).decls "f" [.str "X"] [val (.str "X") "x"]
      (.ret (.ocall (.str "X") (var "x") [])) :=
    .inr ⟨⟨["T"], [rqA]⟩, tUint, [val (tv "T") "x"], .ret (.ocall (tv "T") (var "x") []),
      [.str "X"], tUint, by simp [Program.cat, Program.decls, Item.decls, gA],
      by simp [Decl.inst, Decl.subst, Body.subst, Expr.subst, Expr.substL, Ty.subst, TSubst.mk,
        Param.subst], rfl⟩
  have pB : Picks (progP.cat progQ).decls "f" [.str "X"] [val (.str "X") "x"] (.ret (u32 0)) :=
    .inr ⟨⟨["T"], [rqB]⟩, tUint, [val (tv "T") "x"], .ret (u32 0), [.str "X"], tUint,
      by simp [Program.cat, Program.decls, Item.decls, gB],
      by simp [Decl.inst, Decl.subst, Body.subst, Expr.subst, Ty.subst, TSubst.mk, Param.subst], rfl⟩
  have hvs : VTys (progP.cat progQ).decls [.tuple []] [.str "X"] := .cons (.tuple hX .nil) .nil
  have b1 : EBody (progP.cat progQ).decls (bindParams [val (.str "X") "x"] [.tuple []])
      (.ret (.ocall (.str "X") (var "x") [])) (.atom (.uint (BitVec.ofNat 32 1))) :=
    .E_Return (.E_Obj (.E_Var rfl) hX .nil (.E_Return .E_Const))
  have b2 : EBody (progP.cat progQ).decls (bindParams [val (.str "X") "x"] [.tuple []])
      (.ret (u32 0)) (.atom (.uint (BitVec.ofNat 32 0))) := .E_Return .E_Const
  have := hC pA pB (by simp) hvs b1 b2
  simp only [Value.atom.injEq, Four.V.uint.injEq] at this
  exact absurd this (by decide)

end Counter

/-- **(C1) as first stated is false.**  An admitted `p`, a segment `q` that
is ok after it, with no struct, concept or function name shared, `q` alone
meeting `unique`, `coherent`, `oneBest` and `oneType`, and `p.cat q` admitted
at no ranking. -/
theorem c1_false :
    Counter.progP.admitted (Listings.funFirst Counter.progP.decls) ∧
    ItemsOK Counter.progP.decls Counter.progQ.items ∧
    TypesApart Counter.progP.decls Counter.progQ.decls ∧
    FunsApart Counter.progP.decls Counter.progQ.decls ∧
    Unique3 Counter.progQ.decls ∧ Coherent Counter.progQ.decls ∧
    OneBest (Listings.funFirst Counter.progQ.decls) ∧ OneType Counter.progQ.decls ∧
    ∀ R' : Ranking (Counter.progP.cat Counter.progQ).decls,
      ¬ (Counter.progP.cat Counter.progQ).admitted R' :=
  ⟨Counter.p_admitted, Counter.q_ok, Counter.apart_types, Counter.apart_funs, Counter.unique_q,
    Counter.coherent_q, Counter.oneBest_q, Counter.oneType_q,
    fun _ h => Counter.not_coherent h.coherent⟩

end Jlt.Compose
