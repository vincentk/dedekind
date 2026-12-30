> **12-30.** The paper's calculus is now `Jlt/Featherweight.lean` (syntax, static and dynamic rules, the listings) with `Jlt/Total.lean` (total functions, programs without templates). The modules `Loop`, `Cast` and `Fixture` of the older development were removed as unused by the paper; names below that refer to them are historical. The other older modules stay while the paper still cites them.

# Design notes for the Lean development

These notes record why the machine is built as it is.
They are for whoever maintains the Lean files or writes the paper's account of them.
Clause numbers refer to the C++23 working draft N4950.

## Stance

- The standard is the normative text. The machine is faithful to it on the programs it covers, and covers pure calls only.
- The three rules of the posture amend nothing in the standard. Each is the condition under which one operational account of the standard becomes an equation.
- A rule is a boundary of the machine, not a hypothesis of a theorem: the machine has no rule for what a posture rule forbids.

| Rule | Bounds | Account of the standard | Construct in System F |
|---|---|---|---|
| 1, pure functions | the run time | a call and its local state | λ |
| 2, parametric polymorphism | the type checker | template instantiation | Λ with a record |
| 3, structural recursion | the grammar | the loop | iteration |

Rule 2 is Rule 1 one level up, with the record added: Rule 1 is about values constrained by types, Rule 2 about types constrained by concepts.
Both are closedness conditions, no free state and no free names.

## Three tiers

    Jlt_list  ⊆  Jlt  ⊆  posture

| Tier | Defined by | What it lets one check |
|---|---|---|
| Posture | Criteria whose breach can be seen | That a program is not in Jlt |
| Jlt | Criteria for having a meaning | The affirmative, in principle |
| Jlt_list | A grammar, with proofs here against the machine | That Jlt is inhabited by a non-trivial fragment that can be extended |

Jlt and Jlt_list need not be complete for the posture. They need only be sound.
The posture must not forbid what may later be wanted. The test for a restriction: is a breach an obstacle to having a meaning, or only something not yet proved? An obstacle belongs to the posture, everything else to Jlt or Jlt_list.

| Restriction | Tier |
|---|---|
| No input but the arguments, no effect but the result | Posture, Rule 1 |
| A body uses a parameter only through what its constraints name | Posture, Rule 2 |
| Removing the chosen definition changes no value | Posture, Rule 2 |
| The bound of a loop or recursion is stated | Posture, Rule 3 |
| Constraints are stated as if by conjunction | Jlt and Jlt_list: a criterion for the affirmative |
| Strict typing, casts only to unsigned atoms and `byte` | Jlt_list |
| One accumulator and one assignment in a loop | Jlt_list |
| `if` only with `else` and matching branches; the guard on a divisor written as a test | Jlt_list |
| A struct's fields are public and a specialisation keeps them; no address is taken | Jlt_list |
| A record's field is one operator or one call | Jlt_list |
| A single thread | Jlt_list: a pure computation on another thread has no effect but its result, so threads are no obstacle |

## Coherence

The overloads of a name are one polymorphic function presented in pieces: functions on overlapping domains that agree where they overlap are one function on the union.
The domain of a definition is the set of types at which it can be chosen: the types that satisfy a template's constraints, or the one type of a function that is not a template, of an explicit specialisation, or the pattern of a partial one. A concrete type is the limiting case.
The criterion, in terms of what the compiler chooses: if the definition chosen at a type were removed, and another could then be chosen, no value would change. It is a test one can run.
C++ permits overlapping definitions and resolves a use by ranking those that apply, rejecting it where none is best ([temp.func.order]/6.4, [over.match.best]/2.4, [temp.constr.order]). Haskell forbids overlap by default. So in C++ coherence is asked of the program.
Constraints stated as if by conjunction make the choice orderable and entailment a matter of inclusion: the constraints of a declaration are joined by a logical and ([temp.constr.decl]/3.3), `A ∧ B` subsumes `A` ([temp.constr.order]/1), a negation is an atomic constraint and two equal negations do not subsume one another ([temp.constr.op]/5, note), and two atomic constraints are identical only if formed from the same appearance of the same expression ([temp.constr.atomic]/2), so constraints are comparable through named concepts. This is a criterion for the affirmative, not a rule of the posture: a disjunction has an image, a choice between two records, and a negation that only steers a choice is harmless under the criterion by removal.
Proved here for one pair, `times` at `bit_not<byte>` against the template (`Fixture.coherent`).

## Where the machine meets the standard

Each row is a place where the standard leaves a choice open, has no closed statement, or is departed from.
These are findings to report in the paper.

| Kind | Place | Treatment | Lean |
|---|---|---|---|
| Open choice | Order in which arguments are evaluated ([expr.call]/7) | Proved not to matter | `Machine.args_any_order` |
| Open choice | When a parameter's lifetime ends | Proved not to matter | `Machine.run_store` |
| Hole | No closed statement of template instantiation ([temp.inst], [temp.spec.general]) | Under Rule 2, instantiation is substitution and cannot fail | `Generic.use_defined` |
| Hole | No check of a template's body against its constraints | The check at the archetype | `Generic.WT_of_arch`, `Generic.use_defined_arch` |
| Deviation | A temporary bound to a reference parameter lives to the end of the full expression ([class.temporary]/6.9); the machine releases it at return | Proved unobservable for pure calls: a machine that keeps the call's objects to the end of the full expression gives the same value and the same final store. Nothing names them after the return, reading has no effect, and the machine's values have no destructor. Not yet lifted to bodies with statements | `Temp.full_iff` |
| Boundary | Member access reads the member subobject ([expr.ref]/6.2); the machine reads the object and takes a component | The values agree. The readings differ only for a program that takes an address, and Jlt takes none | `Record.field_read` |
| Boundary | Assignment at class type is member by member ([class.copy.assign]/12); the machine replaces the whole value | The same for a tuple, since Rule 1 excludes an assignment with an effect | `Record` |
| Obligation | Coherence: every overload that can be chosen gives the value the one template gives | Required of the program, not checked. Proved for the one pair the listings show, `times` at `bit_not<byte>` | the choice `own`; `Fixture.coherent` |
| Obligation | A caller's constraints entail its callee's | Follows from Rule 2; a hypothesis of the archetype lemma | `Generic.Ren` |

## Decisions

**Templates.**
The check is at the definition, against only what the constraints name, and not C++'s check at each use.
An archetype is a type with no value at which no operator is typed.
It stands for the bound type variable of the image with its record: Siek and Lumsdaine (2000, Section 5) use archetype classes to test that concepts cover a component, and note (Section 6) that separate type checking makes them unnecessary.
Typed at the archetype implies typed at every choice, provided no operator mentions the archetype and each callee's scheme is closed under the renaming.

**Required expressions.**
In C++ a required expression is not called. An expression such as `~x` in a body is resolved at each instance to one operator or one function, applied to its operands.
In the Lean a required expression is an abstraction: a tree over its own numbered parameters, with nothing else free. Putting it in is substitution for bound variables, and no capture is possible.
A record's field is to have the shape C++ gives it: one operator or one call, applied to its parameters in order, each used once.
For such a field, instantiation only renames each field call into that operator or call, with every argument kept once and in place (`Shape.stmt_inst_simple`), so evaluation by name and by value perform the same evaluations.
In general, in a strongly normalising and confluent calculus every order of reduction reaches the same normal form (Girard, Lafont, Taylor 1989, Chapter 14), so the agreement on the System F side is a cited theorem.

**Classes.**
A struct is a tuple with named fields.
A struct value is one value with components. The standard's layout (contiguous bytes, order of members, padding) is not modelled, and a separate cell for each member would claim more than the standard does, namely no padding.
Fields are immutable because the machine has no rule that writes one, not because of `const`. Assignment of a whole value to a local is allowed.
A value carries no class name; the name is in the type. C++26 reflection is the same: its queries are `consteval` and start from a construct in the source.
A call of an object is a call of its call operator ([over.call]/1).

**Struct templates.**
A struct may be a template where a parameter occurs only as the type of a field or in the signature of its call operator, and it is always written applied.
A specialisation, explicit or partial, keeps the fields, and its call gives the value the template's call gives: the criterion by removal, applied to a struct. A specialisation with other fields is ruled out of Jlt, where the layout is the interface. It is not forbidden by the posture: a struct with hidden fields has a meaning as an abstract type.
A type member defined by specialisation is a type determined by the arguments. Its image is one more type variable, at the archetype one more archetype, and the free theorem then quantifies over it too. It is in Jlt and not yet in Jlt_list; no proof here covers it.
`Pair<T>` is then the product of its field types at `T`, expanded at each use. Inside a template with parameter `T` it is a type with a free variable, so no operator on types is abstracted over and the image stays in System F.
At a struct of archetypes, building it and reading its members are typed and nothing else is (`Poly.only_struct`, `Poly.compl_get_arch`), so the struct template opens no way round Rule 2. The renaming of types is defined on their structure and passes through the constructor (`Poly.subR`).
The reason to have it: the kernel's loop has one accumulator, so a loop over several variables of parameter type needs a struct over those types. `Poly.both` is that case, checked at the archetypes (`both_WTF`), run at `byte` for every pair and count (`both_run`), and tested (`both_test`). Its image in the target is not stated.

**Bits.**
The value of an atom is its bit sequence. A struct is never read as bits, since padding has no determined value.
`std::strong_order` at a floating type is consistent with IEEE's `totalOrder` ([cmp.alg]/1.3), a function of the value. `std::bit_cast` gives each bit of the source's object representation ([bit.cast]/2), which at an atom without padding is its value's bits.
Conversions between atoms of the same width are admissible. A read of an atom as bytes in sequence is not, since byte order is the implementation's choice.

**Addresses.**
Jlt takes no address and has no pointer arithmetic.

**Expressions and statements.**
These are the standard's categories ([expr], [stmt]).
In C++ an assignment is an expression. In the kernel it occurs only as a statement, and its value is never used.

**Conditionals.**
The kernel has one conditional, `c ? a : b`, which has two branches by its grammar.
`if (c) s else t` is sugar for it where both branches return or both assign to the same variable: `if (c) return a; else return b;` is `return c ? a : b;`, and `if (c) x = a; else x = b;` is `x = c ? a : b;`. Both equations hold on the machine, and so does the rewriting of a whole body (`Shape.ite_ret`, `Shape.ite_assign`, `Shape.desug_iff`).
An `if` without `else` has no meaning. An early return is written with the rest of the body in the `else`.

**Guards.**
A partial operator is typed only in the branch of a conditional whose test compares its divisor with zero, in the branch where the divisor is not zero.
The test and the divisor are the same expression, written the same way: under Rule 1 an expression has no effect, so comparing the two texts is enough.
The rule is syntactic. A divisor that is non-zero for a deeper reason still needs the test written.
It is set as a judgement of its own (`Shape.GTy`, sound by `Shape.gty_sem`): the body of `Euclid` in Listing 3 is accepted, and a bare `a % b` is not (`Shape.euclid_gty`, `Shape.mod_bare`).
`Templates.Guards`, which allows only a test built from the operator's own operands and cannot express the comparison with `0u`, is still in place beside it.

**Statements.**
The typing of statements (`Jlt.Typed`) is stricter than C++ in three places: no implicit conversion, to `bool` in a condition included; the only loop is the counted one, with neither counter nor bound assigned in its body; a body returns on every path, where C++ makes flowing off the end undefined at run time ([stmt.return]/4).
**Loops in templates.**
A loop carries a record for its step, as a use does, so the dictionary is passed into the step (`Templates.Tree.loop`, `Eval.loop`, `Tgt.loop`). A template passes its own record on (`Image.selfRec`). A loop whose step calls no field reads none of it and is as before.
The laws of the target changed for the loop: `beta_loop` steps by a use at the record.
The image of `times` is the loop at the template's own record (`Image.times_image`), its step is `q.call f (π₁ p)` (`Image.step_image`), and the machine's value at a use of `times` as printed is the normal form of that image (`Image.times_join_image`), at `Euclid` with `Pair` and at `bit_not<byte>` with `byte`.
What remains a reading: that the target's loop with `beta_loop` stands for the printed `π₁ (iter (nat n) … (x, 0))`. The join is proved for a record whose field is a call of a call operator, not yet for one whose field is an operator.

**Conversions.**
Typing is strict: an assignment needs the variable's type exactly, and the only conversion is the identity.
A conversion is an operator in the tree, as it is a node in the compiler's resolved tree. In the source it is `static_cast`, and an implicit conversion is sugar for it.
The kernel admits `static_cast<b>(e)` from an integer literal or an unsigned atom to an unsigned atom or `byte`. Its value is the source's value modulo 2^N, N the width of `b` ([conv.integral]/3; for `byte`, an enumeration with the fixed underlying type `unsigned char`, [expr.static.cast]/10 and [cstddef.syn]). A cast exists wherever an implicit conversion does ([expr.static.cast]/4).
`size_t i = 0` is the cast of the literal, and the loop runs as with the literal at its type (`Cast.cfor_iff`). `0_b` is a call of the literal operator ([lex.ext]/3), whose body is a cast (`Cast.ub_zero`, `Cast.flip_test`).
No cast to or from a signed type other than a literal, none at a floating type, none at `bool`.

**Partial operators.**
`%` has no value at divisor 0 ([expr.mul]/4). A conditional runs only the branch it selects, so the guard a program writes is enough (`Record.euclid_ev`).

**The counted loop.**
The kernel's form with a bound is `for (size_t i = 0; i < n; ++i) x = e; return x;`, counting up from zero, with `n` unsigned and not assigned.
`std::ranges::fold_left` is not the primitive: its specification returns a pair and brings in ranges, `invoke` and `move`.

**The target.**
System F is not built in the Lean. The target is a structure with assumed laws (`Templates.Tgt`, `Templates.NormalForms`), each law restricted to well-typed terms (`Tgt.ok`), as MetaCoq does for strong normalisation (Sozeau et al. 2020).
The laws are cited: normal forms of typed terms exist and are unique, reduction preserves typing and subterms of a typed term are typed (`Templates.Typing`), the conditional and the iteration compute.
Two statements are ours and no citation supplies them. A typed tree has a well-typed image (`Types.ImageOK`): the Lean proves the half on our own judgement, typed at the archetype is typed at every choice, and the paper argues the rest rule for rule. A record in the image is its fields (`use_fields`, `loop_fields`), so that instantiation is substitution on the image (`Templates.image_read`).
The fallback, if the cited laws or the argument on paper are not accepted, is to port the syntax and typing of an existing System F in Lean and prove `ImageOK` on top of it. Three such developments exist with strong normalisation proved; none was built or checked by us.
The paper's `Nat` is `∀X. X → (X → X) → X`, Girard's order of arguments, in which every closed normal term is a numeral; products and bits are encoded, so the cited theorems for pure System F apply.

## Coverage of the listings

The Lean stops when every listing as printed has its claim proved from the machine to the image.
The listings are printed from `tools/jlt-lint/fixtures/involution.cpp`.

| Listing | Lean |
|---|---|
| 1, `flip` and `twice` at `byte` | `Machine.flip_test`, `Machine.twice_test` |
| 2, `flip` under `HasBitFlip` | `Generic.use_defined_arch`, `Generic.byte_test`, `Generic.size_test` |
| 3, `times`, `Pair`, `Euclid`, `gcd` | `Record.gcd_spec`, `Record.gcd_test`, `Typed.times_defined`, `Image.times_join_image` |
| 4, `times` at `bit_not<byte>` | `Fixture.coherent`, `Fixture.listing4_test`, `Fixture.listing4_big` |
| Further tests of the fixture: `Succ`, `Pred`, `odd`, `include`, `nonzero`, `sum_below` | `Fixture.*_test`, `Fixture.sum_run` |

Outside the Lean: `inverse_of` and `IsInvolution` (a trait on types), `Step<F, T>` (a class template), `times_as_read` and `sum_below_as_read` (`fold_left` over `iota`), and `std::logical_not`.
The casts of the listings and of the fixture are in `Cast`, which extends the signature of `Fixture`.
`Fixture` has a signature of its own, and its `times` is the statement of `Record.timesBody` over that signature; the two are linked through the value (`Fixture.record_use`), not by a map of signatures.

## To verify at the source before citing

- The numbers of Barendregt 1992 in `Templates.Typing` (Lemma 5.2.13, Theorems 5.2.15 and 5.3.33), read from a preprint.
- Plotkin 1975 on call by name and call by value.
- Confluence of System F: the sources read assert it and do not prove it. The paper cites Czajka 2022, Corollary 5.3.
