# Lambda optimization and JavaScript generation

This directory contains the compiler backend after typedtree translation. It
owns the Lambda optimization passes, the JavaScript IR, and JavaScript output.
Lambda itself is defined in [`../typing/lambda.mli`](../typing/lambda.mli).

## Pipeline and code map

Typedtree translation in `compiler/typing/translcore.ml` and
`compiler/typing/translmod.ml` produces the `Lambda` representation defined in
`compiler/typing/lambda.mli`.

`lam_pass_*.ml` and the other `lam_*.ml` modules
: Analyze and transform Lambda. [`lam_compile_main.ml`](lam_compile_main.ml)
  coordinates the backend pass sequence; read it and the Lambda pipeline
  below before inserting or reordering a pass.

[`lam_compile.ml`](lam_compile.ml)
: Lowers Lambda to JavaScript IR. Primitive-specific and FFI lowering is split
  into `lam_compile_primitive.ml`, `lam_compile_external_call.ml`, and related
  modules.

[`j.ml`](j.ml)
: Defines JavaScript expressions, statements, and blocks.

`js_pass_*.ml` and other `js_*.ml` modules
: Analyze and transform JavaScript IR. `js_dump*.ml` renders the final program.
  The driver's [`js_implementation.ml`](../driver/js_implementation.ml) runs a
  source file through all compiler layers.

## Lambda pipeline

`lam_compile_main.ml` runs the passes in a fixed order, with the inlining
rounds in a loop. Each `-debug-ir` dump is named after the pass whose output
it holds, with the round's number for the passes of a round.

| # | pass | what it does here |
|---|---|---|
| 1 | `collapse_var_aliases` | removes `let x = y` |
| 2 | `deep_flatten` | lifts nested lets, replaces a tuple that is only read field by field with its fields |
| 3 | `simplify_exits` | drops unused static exits, inlines those used once |
| 4 | rounds: `collect_info` + `simplify_alias`, `deep_flatten`, `simplify_exits` | inline, then normalize the inlined code; then `collect_info` until it finds nothing new |
| 5 | `simplify_lets` | removes and inlines lets by their uses |
| 6 | `sroa` | turns local refs and mutable records into variables |
| 7 | `simplify_exits` | |

The rounds stop at the first one that gives back the term it was given,
which the passes do when they change nothing, or after `max_inline_rounds`.
Most files change in at most one round; a few need more, as inlining a
function brings code the next round can inline in turn. Some code changes in
every round, such as a chain of functors applied one level at a time, which
gets one more level inlined each round: the cap bounds the work and the code
this makes. After the rounds, the facts are collected again until nothing
changes, within the same bound: that can refine an arity without changing
the term, such as that of a function defined before one it calls.

`simplify_alias` inlines functions and uses what `collect_info` recorded
about each variable: what it is bound to, such as a function, a `Some` or a
block. An inlined body brings new bindings and new known values, so a
later round can resolve more. The facts are collected again before each
round, because the round before rewrote the term and the old entries can
name variables that are gone. The pass also updates the table as it
rewrites, so by its end some entries describe an earlier term.
`deep_flatten` and `simplify_exits` in each round bring the inlined code
back to the shape the next round expects. `simplify_lets` and `sroa`
compute what they need themselves.

`simplify_alias` also folds an option that is only tested, as in a chain
of `Option` helpers: in `let y = c in if y is Some then a else b`, it moves
the test into the branches of `c`. A branch that ends in `Some(e)` takes
`a`, with `e` for the payload, and so does one that ends in a constant
such as `Some(1)`. One that ends in `None` takes `b`. One that ends in any
other option tests it there. When `a` is `y` itself, as in `orElse` or in
`getOr` on an option that is not nested, a branch that ends in a `Some`
built by `Psome_not_nest` becomes a variable recorded as a `Some`, and one
built by `Psome` stays as it is, so the next fold still knows it is a
`Some`. The fold needs a branch of `c` known to be `Some` or `None`, and
at most one branch that ends in any
other option, so that a fold adds at most one test. `a` and `b` may go in
several branches when they are variables or constants that allocate
nothing, and `a` also when it is the payload of `y`. Anything else stops
the fold. The pass works bottom-up, so a chain folds from its first helper
on. Each fold walks the branches of `c` twice, to count how they end and
to rewrite them; these branches hold the folds before it. It also rewrites
`a` and `b`, which in a chain written with `let`s hold the rest of it.
Each of these three walks is bounded, which keeps long chains linear.

When `c` is `Some(e)` itself, the pass records `y` as that `Some` before it
simplifies the code after the `let`, which resolves the tests of `y` there.
All of that code is then the `Some` side, and the fold puts the payload in
place of `y` and of its unwraps. A variable the fold binds to the payload of
a `Some` that is not nested is recorded as such a `Some` itself, so a test
of it in a later round is resolved too.

There is one cross-module inlining phase: `simplify_alias` inlines a full
call of another module's `@inline` function or functor, whose body that
module stored in its `.cmj`, also through a variable bound to it, as in
`let f = M.f`. A call it leaves alone is compiled as a call.
Inlining at the JavaScript level (`js_pass_tailcall_inline.ml`) is a
separate step for local functions.

`sroa` runs last because it is the only pass that creates `Lassign`. Every
pass before it relies on there being none, so a variable keeps the value it
is bound to. With `-check-lam`, `Lam_check.check` checks this after every
pass before `sroa`. A body another module stores was optimized by its own
`sroa`, so a body that assigns a variable is not stored (warning 113).

A function containing raw JavaScript code is not inlined at all, unless the code
is a literal: it may read the function's parameters, or names of its module, by
name (`Lam_analysis.can_inline_body`).

## Changing a representation

`Lambda.t` is private: every term is built through the constructors in
[`../typing/lambda.mli`](../typing/lambda.mli), seven of which normalize as they
build: `apply`, `prim`, `switch`, `stringswitch`, `if_`, `seq` and `not_`.
A constructor may replace a node with an equivalent one, but may not move code
between branches - that is what a pass is for. When adding or changing a
constructor, search every producer, traversal, optimizer, printer, serializer,
and consumer.

Check persistence boundaries as part of the change. `Lambda.t` can be stored in
`.cmj` data through `js_cmj_format`; a constructor or payload change therefore
changes cached compiler data even when generated JavaScript is unchanged.

Keep representation contracts in the owning `.mli`, pass-order or analysis
invariants beside the pass implementation, and this guide limited to
navigation. Remove completed design notes rather than retaining them as an
alternative description of the current backend.

## Testing and inspection

Run the full compiler tests for backend changes:

```sh
make test
```

End-to-end fixtures under `tests/compiler_tests/` check generated `.mjs` output. Add
focused OUnit coverage for an isolated analysis or transformation. Use the
compiler flags below to compare intermediate forms for a small source file:

```sh
./cli/bsc.js -dtypedtree example.res
./cli/bsc.js -drawlambda example.res
```

For backend debugging, use [`printlambda.ml`](../typing/printlambda.ml) at the relevant
pass boundary and remove temporary output before committing.
