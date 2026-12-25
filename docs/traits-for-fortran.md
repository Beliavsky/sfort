# Traits for Fortran in sfort?

An assessment, written 2026-12-25, of whether sfort should implement the
[Traits-for-Fortran](https://github.com/difference-scheme/Traits-for-Fortran)
proposal (a local copy is in `c:\fortran\public_domain\github\Traits-for-Fortran`),
behind a `--traits` option. Nothing here is implemented.

## Recommendation

Not the whole proposal now. If anything, a narrow first stage (below), and
consider the generics of the next standard (Fortran 202Y) first.

## What the proposal adds

It is several language extensions, not one feature:

- traits: `abstract interface :: P`, whose requirements may include
  associated types (`type :: Element`) and `itself`;
- conformances: `implements P :: T ... end implements` and the
  `implements(P)` attribute, for derived types and also for intrinsic types,
  so that `call y%output()` works on a `real(real64)`;
- trait objects: `class(ISum)`, with dynamic dispatch, possibly over
  intrinsic types;
- generic procedures: `sum{INumeric :: T}(x)`, instantiated from the
  arguments without an explicit instantiation, with type sets as
  constraints;
- generic types: `Vector{U}`, with `initial ::` constructors, and `sealed`
  types;
- type inference: `doubles := Vector(0.d0)`.

sfort has no generics machinery today: no templates, no instantiation, no
constraint checking. Everything past traits and conformances is new, each
part comparable in size to sfort's largest existing features (CLASS,
parameterized derived types).

## Reasons to wait

- The design is not settled. It is under discussion (issue #2, reviews in
  December 2026). The LFortran prototype does not follow
  `most-restrictive-plan.md`: it accepts `two_impls_single.f90`, which the
  plan rejects, and rejects `globally_unique.f90`, which the plan accepts.
  An implementation now would chase a moving target, and which semantics to
  follow is itself unclear.
- There is no oracle. sfort's tests compare with gfortran; here every test
  would need a hand-written expected output (as `dot_component_selector`
  has), for a whole language.
- The backend would have to lower everything to standard Fortran:
  instantiate generics, turn trait objects into wrapper types, and turn
  methods of intrinsic types into plain calls. Each is doable, but it
  roughly doubles the work.
- There is no code to run: beyond the repository's examples (about 1200
  lines of Fortran), nothing uses the proposal.

## The case for doing some of it

sfort could be a second prototype, which the discussion lacks, and the first
implementation of the most-restrictive plan's rules: a conformance only in
the trait's or the type's module, at most one conformance per type and trait
in a program, and trait-provided methods callable only where the trait is
accessible. Those checks are mostly compile-time bookkeeping, and an
interpreter is a cheap place to try rules out.

## Stages, if it goes ahead

1. Traits, `implements` for derived and intrinsic types, method calls on
   intrinsic types, `class(P)` trait objects, `sealed`, and rules 1 to 9 of
   the most-restrictive plan. Targets: `globally_unique.f90`, `printy.f90`.
2. Generic procedures with constraints and inferred instantiation, and type
   sets. Targets: `ocp.f90`, `mixed.f90`.
3. Generic types, `initial`, and `:=`. Targets: `vector.f90`, `static.f90`.

## The alternative: Fortran 202Y generics

J3's generics for the next standard (TEMPLATE, REQUIREMENT, INSTANTIATE) are
on track to be standard, and compilers will implement them. They need the
same core machinery as stage 2: constraints, instantiation, checking a
template once. If sfort grows generics, they are the more durable first
target, and traits could reuse that machinery later.

## Evaluation of the proposal, assuming 202Y generics are added

On its merits, given that 202Y generics come: the proposal's own generics
largely duplicate the standard's, but its run-time polymorphism through
traits, without inheritance, fills a gap that 202Y leaves. It would be
strongest cut down to that.

Caveat: this describes J3's generics as last known here (templates with
deferred types, constants and procedures, REQUIREMENT constructs
constraining them, explicit INSTANTIATE, template bodies checked at their
definition). Details, especially of instantiation, may have changed.

### Where they overlap

- Constrained generic procedures (`sum{INumeric :: T}`) and generic types
  (`Vector{U}`) do what 202Y templates with requirements do.
- The constraint models differ: 202Y requirements are structural (a type
  qualifies if the required procedures exist for it), traits nominal (it
  qualifies because `implements P :: T` says so). Both have merits, but two
  parallel generics systems in one language, with different syntax and
  semantics, is the proposal's biggest problem once 202Y exists. J3 is
  unlikely to accept a second one, and users should not have to choose.
- Type sets as constraints (`INumeric` listing `integer` and
  `real(real64)`) are close to what 202Y requirements with generic
  interfaces express; arguably simpler to write, a point for usability
  rather than new capability.

### What only traits provide

1. Run-time polymorphism without inheritance: `class(P)` holding any type
   that conforms to P, including types that existed before P, and intrinsic
   types. Fortran's only run-time polymorphism today is type extension, and
   202Y templates are compile-time only. This is the proposal's most
   valuable and most distinctive part: one cannot today put a `real` and a
   user type behind one interface, or adapt a library's type to one's own
   abstract interface, without wrapper types.
2. Retroactive conformance: declaring that an existing type satisfies a new
   interface. Useful for libraries, but issue #2 shows how hard it is under
   separate compilation; the most-restrictive plan keeps it sound only by
   giving up much of the retroactivity the paper sells.
3. Associated types (`type :: Element` in a trait), which make an interface
   generic without making it a template; 202Y has no direct equivalent
   known here.
4. Implicit instantiation and `:=` type inference: large usability gains,
   which the paper rightly stresses, but independent of traits. They could
   be proposed as extensions of 202Y templates, which (as far as known here)
   need explicit instantiation.

### Weaknesses besides the overlap

- Bundling: traits, generics, inference, `initial` constructors, `sealed`
  and methods of intrinsic types are pitched as one holistic package.
  Several are separable, and bundling makes each harder to adopt and to
  judge.
- Methods of intrinsic types (`call y%output()` for a `real`) are the most
  invasive part. Who may declare them, how a client finds them, and what two
  declarations mean is exactly the unresolved issue #2, a sign the design is
  not finished.
- It leaves out what Fortran users most want from generics: genericity over
  kind, rank and attributes, deferred to future extensions. 202Y at least
  has deferred constants, which help with kinds, though not with rank.
- The claims outrun the evidence: traits are called "a prerequisite in
  order to call a language design modern" and the result "incomparably more
  powerful", on the strength of about 1200 lines of examples and a partial
  prototype that does not follow the proposal's own plan. The performance
  claims (static dispatch enabling inlining) are plausible but not shown.
- Its interaction with CLASS, SELECT TYPE and EXTENDS: the `Interop/`
  examples begin on it, but a second dispatch mechanism beside type-bound
  procedures needs a precise account of which one wins.

### How to reshape it

Drop its own generics syntax, and make it two proposals that build on 202Y:

1. Traits for run-time polymorphism and conformance: trait objects, nominal
   conformance with coherence rules (the most-restrictive plan is a sound
   start), associated types; ideally a trait could also serve as a 202Y
   requirement, so that one declaration both constrains templates and
   defines trait objects.
2. Usability for 202Y templates: implicit instantiation from the
   arguments, and `:=` inference.

Each fills a gap 202Y leaves, and neither competes with it: more likely to
be adopted, and much easier to evaluate.

### For sfort

If 202Y generics come, implement them first: they are standard, other
compilers will eventually provide an oracle, and their machinery
(instantiation, constraint checking) is what the generic parts of traits
would need anyway. Of the traits proposal, only part 1 would then be worth
prototyping, mainly as a contribution to the discussion.

## Decision

Open: stage 1 of traits behind `--traits`, the 202Y templates first, or
neither for now.
