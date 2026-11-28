---
name: ocaml
description: Design OCaml code with a typed pure core, explicit module boundaries, and isolated effects.
---

# Explicit Functional OCaml

Build OCaml programs whose structure is a faithful refinement of the problem
domain.  Make domain values, alternatives, invariants, state transitions,
outcomes, dependencies, and effects visible in types and module interfaces.
Keep stable decisions public and representation choices private so that the
implementation can change without spreading change to its clients.

This skill favours a pure functional domain model, but it does not turn OCaml
into a fictional pure language.  Mutation, exceptions, objects, functors,
first-class modules, effect handlers, and imperative loops are tools.  Use one
only when it expresses a concrete requirement more clearly than the simpler
functional form, and confine its consequences to a small owned boundary.

Repository instructions, existing public contracts, the supported OCaml and
Dune versions, and the project's formatter/linter configuration take
precedence.  Preserve their established conventions unless the task explicitly
changes them.

## Causal chain

Design and review in this order:

> domain mental model -> ubiquitous language -> conceptual distinctions ->
> domain algebra -> type algebra -> public interface -> laws and examples ->
> executable specification -> implementation

Do not let a JSON payload, database row, HTTP request, framework object, or
convenient primitive become the domain model merely because it is the first
representation encountered.

## Essential rules

1. **Discover the domain vocabulary first.** Name values, commands, events,
   states, units, actors, and errors as domain experts do.  Keep concepts
   distinct even when they share a representation.  A word may legitimately
   mean different things in different bounded contexts.
2. **Let data lead.** Use a variant for a closed alternative, a record or tuple
   for simultaneous facts, and a function for a transformation.  Use GADTs
   only when a constructor genuinely refines an index or ties a result type to
   an input; an ordinary variant is clearer for ordinary alternatives and
   error cases.
3. **Encode stable invariants at construction.** Introduce a domain-specific
   type when a primitive carries a distinct meaning, unit, encoding, or
   invariant.  Provide a checked constructor/parser and hide the representation
   if exposing it would let callers forge invalid values.  Do not create a
   wrapper merely because a local `int` or `string` exists.
4. **Make alternatives and outcomes explicit.** Match variants exhaustively and
   name the meaningful cases.  Use `option` when absence needs no explanation;
   use `('a, error) result` when the caller must distinguish a normal rejection
   or failure.  A Boolean, a sentinel, or a free-form error string is not an
   adequate replacement for a domain outcome.
5. **Keep decisions pure.** A domain calculation or state transition accepts
   domain values and returns domain values, outcomes, and possibly event or
   intent descriptions.  It does not read ambient time, mutate shared state,
   write a log, call a database, make a network request, or perform UI work.
6. **Use modules as abstraction barriers.** A module owns a coherent hidden
   decision, not every noun or every function.  Its public interface states
   what clients may depend on; its implementation may be replaced while that
   contract remains true.
7. **Prefer readability over clever compression.** Use domain names, ordinary
   OCaml forms, small named intermediate values, and local helpers.  Introduce
   an abstraction only when it captures a stable shared meaning, not merely a
   repeated token sequence.
8. **Optimise from evidence.** Establish a simple correct version, measure an
   actual bottleneck, then isolate a justified low-level or mutable
   optimisation behind the same contract.

## Types, invariants, and outcomes

### Distinctions worth encoding

- Give values a named type when mixing them would be a domain defect: for
  example, `Customer_id`, `Money`, `Percentage`, `Email_address`, or
  `Quantity`.  A private type behind an `.mli` and a smart constructor is often
  the right representation for a validated value.
- Use a closed variant for a finite, disjoint domain such as command kind,
  lifecycle state, or domain error.  Use a record when the facts coexist.
- A representation invariant is a concrete proposition.  If a type claims
  `Bytes32`, its constructor must check exactly 32 bytes; if it claims a
  non-empty name, construction must reject empty input.  Test both acceptance
  and rejection at the boundary.
- Do not claim that a dynamic input is statically impossible.  Parse and check
  it when it enters; once refined, pass the checked value rather than its raw
  representation through the core.

### Opaque and visible data are both valid contracts

An algebraic data type need not always be opaque.  Choose deliberately:

- If clients must branch on the alternatives as part of their job, export the
  variant and its constructors; exhaustive matching is part of the contract.
- If construction must enforce an invariant or the representation may change,
  export an abstract/private type and smart constructors, queries, and
  transformations.
- If clients need both, expose a safe eliminator/view or a public variant that
  cannot represent an invalid value.

Do not export a record field or constructor merely for test convenience.  Do
not hide a variant merely by reflex when callers legitimately need to make a
domain decision from its alternatives.

### Errors, assertions, and exceptions

- Use `option` for expected absence and `result` with a named error variant for
  expected failure.  Prefer a structured error over a message string whenever
  callers may react differently to its cases.
- Exceptions are appropriate for a violated internal invariant, a truly
  exceptional library failure, or a narrow performance-sensitive backtracking
  implementation.  Catch and translate them at a specific boundary when the
  caller needs an explicit outcome.  Never blanket-catch `exn` and silently
  continue.
- Use `assert` for a programmer-facing internal claim that is already ensured
  by the surrounding code.  It must not be the sole validation of untrusted
  data or an expected domain failure: assertion checking can be disabled with
  OCaml's `-noassert` option.
- Do not use `assert false` to complete an allegedly impossible match over a
  public or untrusted variant.  Revisit the type, exhaust the cases, or perform
  the foreign-value translation at the boundary.

## Modules and public interfaces

An `.ml` file is a module implementation; an `.mli` file is an explicit mask
over its public interface.  A module type (`sig ... end`) is a reusable
interface, and a functor is a function from modules to modules.  Keep these
distinctions clear.

- Write an `.mli` for every public library module and every module that
  establishes a meaningful domain boundary.  It should document exported
  values, public types, normal error outcomes, invariants, laws, complexity
  obligations, and effects where these are non-obvious.
- A small private implementation module may omit a separate `.mli` when its
  containing library wrapper or parent module deliberately keeps it private.
  Do not use omission accidentally: without an `.mli`, every top-level binding
  is public to other modules in the same library.
- Use the `Module.t` convention when a module owns one principal type.  Do not
  force it onto a module whose natural interface has several independent types.
- Prefer qualified names for modules with common exports.  A local `let open`,
  `Module.(...)`, or a top-level `open` is appropriate when it makes a coherent
  expression or specialised vocabulary clearer; avoid broad openings that make
  name provenance ambiguous.
- Use a functor when the *module-level contract* is the parameter: for example,
  a collection needs one coherent `compare` operation or an implementation is
  generated from several compile-time dependencies.  Prefer a normal function
  parameter for one value-level dependency.  Use a first-class module only when
  implementations must be chosen or stored at runtime.
- Do not create a module, functor, signature, or wrapper just to remove a few
  repeated lines.  Create one to protect a real invariant, to publish a stable
  algebra, or to make a genuine dependency replaceable.

## The default software architecture

Start with the smallest architecture that makes effects and ownership visible.
For many programs, a domain library plus an executable composition root is
enough.  Grow into the following roles only when the problem warrants them:

```text
untrusted transport / database / CLI input
                |
                v
adapter: decode, authenticate, validate, translate
                |
                v
application: select a use case and coordinate required ports
                |
                v
domain: checked values, pure rules, state transitions, events or intents
                |
                v
application: map the decision to the required external work
                |
                v
port interface: capability needed from the outside world
                |
                v
adapter: database, clock, HTTP client, file system, queue, presentation
```

The **domain** owns ubiquitous-language types and pure behaviour.  It does not
depend on Dune, HTTP, SQL, a clock implementation, logging, or framework types.

The **application** owns use cases: it turns a checked command into a domain
decision, coordinates transactional/concurrency policy, and requests external
work through a capability it actually needs.  It must not become a generic
`Service` layer that re-homes domain rules or exposes database-shaped values.

A **port** is a small module type or function record owned by the application
side, named for the required capability (`Order_store`, `Clock`, `Notifier`),
not the vendor or protocol.  Do not define a port for every dependency by
habit; define one where a dependency crosses a semantic or technical boundary
and a substitute is useful for testing or composition.

An **adapter** translates between a port and a technology.  It validates data
on ingress, turns a domain outcome into an external response on egress, and
contains technology-specific exceptions, retries, mutable caches, credentials,
and logging.  The term is useful when it clarifies the boundary; do not replace
the domain's vocabulary with architecture labels.

The **composition root** is the executable or outermost library code that
chooses concrete adapters and wires dependencies.  Only it should know the
complete object graph, environment configuration, and concrete infrastructure
choices.

Source dependencies point inward:

```text
entry point / infrastructure adapter -> application -> domain
```

At runtime an application may call a port implemented by an adapter.  That is
not a dependency inversion violation when the application owns the port
interface and the adapter merely implements it.

### Module layout follows domain complexity

Partition vertically by bounded context and domain responsibility, not
horizontally into universal `models/`, `services/`, `repositories/`, and
`utils/` directories.  Keep modules at the same abstraction level within a
layer.  A high-level order decision should not unpack SQL rows, URLs, or bytes,
then reconstruct domain values repeatedly.

For a Dune library, use its wrapper module and explicit `.mli` files to present
the intended public surface.  Keep implementation modules unexposed unless
they are independently meaningful public concepts.  Split a library when it
has a separately versioned/stable interface, a materially different dependency
set, or an independent testing/deployment concern--not merely to satisfy a
layer diagram.

## State machines, descriptions, and interpreters

### State transitions

Use an explicit state machine when the domain has a real lifecycle, protocol,
or legal-transition problem.  Model states and commands as variants, then write
a total transition:

```text
command -> state -> (next_state, domain_events) result
```

Use a GADT only when indexing a command by its permitted state gives a useful
compile-time guarantee and the added type complexity pays for itself.  A normal
variant plus a total transition returning a named error is the default.  Do not
invent an FSM for a calculation that has no meaningful state.

### Choose a representation for its actual need

Do not conflate these techniques:

- **Ordinary values and functions** are the default for a pure calculation or
  transition.  OCaml syntax and functions already express this directly.
- **An initial encoding** is a small variant AST of commands or intents.  Use it
  when the request itself is durable domain data that must be inspected, stored,
  replayed, optimised, tested, or interpreted in more than one way.
- **A module type plus functor, or a record of operations**, expresses a small
  capability contract with alternate compile-time implementations.  Use it when
  a client needs an abstract dependency and multiple implementations improve
  composition or testing.
- **OCaml 5 effect handlers** are for resumable control flow, fibres,
  generators, or user-level concurrency.  Use them when that runtime
  control-flow semantics--not merely domain “effects”--is required.

An initial AST and a module/functor interface are alternatives in many cases,
not layers that must always be stacked.  A normal pure function does not need to
be wrapped in a DSL or interpreted.  Conversely, if an intent must be audited,
queued, replayed, or interpreted by both a simulator and production adapter,
make that intent a small closed variant and give each interpreter a clear
contract.

OCaml 5 effect handlers are runtime operations with continuations; they are not
automatically safe, asynchronous, or equivalent to a domain event.  Use them
only when their control-flow model is required, handle them deliberately, and
keep them out of a domain API unless the domain truly owns that semantics.

## Coding style

- Use `match` or function clauses for variants and structural decomposition.
  Use `if`/`then`/`else` for a Boolean choice, `when` for a guarded pattern, and
  a clearly named predicate for a compound condition.  Do not mechanically
  match on `true` and `false`.
- Make concrete-domain matches exhaustive and non-redundant.  Avoid an
  unnecessary catch-all branch, because it hides additions to the variant.  A
  wildcard is valid when its alternatives are deliberately equivalent and the
  contract makes that clear.
- Use `function` when a single argument is naturally scrutinised; use an
  explicitly named parameter plus `match` when its name helps explain the
  calculation or additional arguments need to be visible.  Neither form is a
  universal requirement.
- Bind a destructured value with `let` only when the pattern is statically
  exhaustive.  Otherwise use `match`; a partial binding can raise
  `Match_failure`.
- Use consistent, domain-meaningful names.  Public names should be complete and
  stable; narrow local names may be brief.  Use `x :: xs` when the names express
  head and tail, not as a replacement for a clearer domain name.
- Keep algorithmic helpers local until a second independent, semantically
  identical use establishes a public abstraction.  Do not deduplicate code that
  merely looks similar but has different domain meaning.
- Use the repository's formatter (normally `ocamlformat`) and compiler warning
  policy.  Treat newly introduced relevant warnings--especially inexhaustive
  matches, unused values, and accidental partiality--as defects rather than
  suppressing them without a boundary-specific explanation.

## Tests and change discipline

Specify behaviour at the interface before relying on its implementation:

- State the interface's laws, examples, accepted input, normal failures,
  invariants, and effect contract in its `.mli` or adjacent public
  documentation.
- Test constructors and parsers at their boundary values; test every meaningful
  domain alternative and error outcome; test state-transition laws and emitted
  intents/events.
- Use property tests when a law is more informative than examples.  Use the
  project's test stack; `QCheck` and `Alcotest` are good options when already
  appropriate, but do not add them merely because this skill names them.
- Prefer public behavioural tests over tests that assert a private record
  layout, call sequence, or helper name.  A difficult private algorithm may
  have focused tests through a narrow internal contract, but those tests must
  still assert meaningful behaviour rather than implementation trivia.
- Keep pure tests separate from adapter integration/contract tests.  Use a fake
  port for application tests; use a real controlled dependency for an adapter's
  translation and persistence/network contract.

For every change, inspect repository instructions and the starting state; make
one coherent semantic change; inspect the complete diff; run the narrowest
relevant formatter, build/typecheck, and tests; then report the commands that
actually ran and their results.  Never claim validation that did not occur, add
dependencies without justification, or modify unrelated work.

## Sources and scope notes

- [OCaml Programming Guidelines](https://ocaml.org/docs/guidelines) support
  coherent documented interfaces, qualified names with considered `open`s,
  exhaustive pattern matching, and readability before premature optimisation.
- [OCaml modules](https://ocaml.org/docs/modules) explains that `.mli` files
  restrict a module's otherwise public surface, and distinguishes qualified and
  local-open use.
- [OCaml functors](https://ocaml.org/docs/functors) distinguishes module
  parameterisation from ordinary functions; use this distinction when selecting
  a dependency boundary.
- [OCaml error handling](https://ocaml.org/docs/error-handling) distinguishes
  exceptions, `option`, and `result`; expected non-bug failures normally merit
  an explicit outcome.
- [The OCaml effect-handler manual](https://ocaml.org/manual/5.3/effects.html)
  documents effect handlers as synchronous runtime control flow and notes that
  unhandled effects raise `Effect.Unhandled`; this is why they are not a
  blanket architecture pattern.

The point is not to create a miniature virtual machine, an abstract interface
for every line, or an architectural layer for every directory.  It is to make
the domain model and its boundaries explicit enough that ordinary OCaml code
can be changed, verified, and understood with confidence.
