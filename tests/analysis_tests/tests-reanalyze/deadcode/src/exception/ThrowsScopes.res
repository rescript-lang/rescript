// An interface's @throws is resolved after the interface's own open.
let catchIfaceOpen = x =>
  try ThrowsIfaceOpen.find(x) catch {
  | ThrowsErrors.NotFound => 0
  }

// An alias of an alias in another file
module M = ThrowsAlias.L

let catchAliasChain = s =>
  try M.parse(s) catch {
  | M.E => 0
  }

// An include of an include
module Twice = {
  include ThrowsReexport
}

let catchIncludedTwice = s =>
  try Twice.parse(s) catch {
  | ThrowsLibExn.E => 0
  }

// A functor body's own exception
module MakeThrower = (X: {}) => {
  exception Inner

  @throws(Inner)
  let throwInner = x => x > 0 ? x : throw(Inner)

  let catchInner = x =>
    try throwInner(x) catch {
    | Inner => 0
    }
}

// A list payload
@throws(list{ThrowsErrors.NotFound, Not_found})
let listPayload = x => x > 0 ? throw(Not_found) : throw(ThrowsErrors.NotFound)

// An exception of the runtime, whose .cmi keeps no locations
@throws(Lazy.Undefined)
let lazyUndefined = () => throw(Lazy.Undefined)

let catchLazyUndefined = () =>
  try lazyUndefined() catch {
  | Lazy.Undefined => 0
  }

// A recursive module's own exception is not the file's E: reported.
exception E

module rec RecA: {
  exception E

  @throws(E)
  let f: int => int
} = {
  exception E

  @throws(E)
  let f = x => x > 0 ? x : throw(E)
}

let catchOnlyOuterE = x =>
  try RecA.f(x) catch {
  | E => 0
  }

// A module sealed with a module type whose let declares the @throws: the
// declaration's exception is the one callers catch.
module type SealedType = {
  exception E

  @throws(E)
  let f: unit => unit
}

module Sealed: SealedType = {
  exception E

  @throws(E)
  let f = () => throw(E)
}

let catchSealed = () =>
  try Sealed.f() catch {
  | Sealed.E => ()
  }

// Known limit: when only the implementation declares the @throws, its E is
// the implementation's own, while callers see the module type's E: reported.
module type SealedPlainType = {
  exception E
  let f: unit => unit
}

module SealedPlain: SealedPlainType = {
  exception E

  @throws(E)
  let f = () => throw(E)
}

let catchSealedPlain = () =>
  try SealedPlain.f() catch {
  | SealedPlain.E => ()
  }

// A variant constructor declared later does not hide the exception.
exception Shadow

type shadowing = Shadow | Other

@throws(Shadow)
let throwShadow = () => throw(Shadow)

// Messages name an exception as the code they are about would.
module Nest = {
  exception NestE

  @throws(NestE)
  let f = () => throw(NestE)

  let uncaught = () => f()
}

// A template string names an exception as a string does.
@throws(`Not_found`)
let templatePayload = () => throw(Not_found)

// A top-level expression in a nested module: the message names TopE as the
// code there would.
module Top = {
  exception TopE

  @throws(TopE)
  let f = () => throw(TopE)

  f()
}

// Two exceptions that shortening would give the same name keep their full
// names.
module Shadowing = {
  exception E

  @throws(E)
  let g = () => throw(E)

  module Inner = {
    exception E

    @throws(E)
    let f = () => throw(E)

    let both = () => {
      f()
      g()
    }
  }
}
