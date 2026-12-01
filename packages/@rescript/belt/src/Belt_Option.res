/* Copyright (C) 2015-2016 Bloomberg Finance L.P.
 * Copyright (C) 2017- Hongbo Zhang, Authors of ReScript
 *
 * SPDX-License-Identifier: MIT
 */

@inline
let keep = (opt, p) =>
  switch opt {
  | Some(x) as some if p(x) => some
  | _ => None
  }

@inline
let forEach = (opt, f) =>
  switch opt {
  | Some(x) => f(x)
  | None => ()
  }

let getOrThrow = x =>
  switch x {
  | Some(x) => x
  | None => throw(Not_found)
  }

let getExn = getOrThrow

external getUnsafe: option<'a> => 'a = "%identity"

@inline
let mapWithDefault = (opt, default, f) =>
  switch opt {
  | Some(x) => f(x)
  | None => default
  }

@inline
let map = (opt, f) =>
  switch opt {
  | Some(x) => Some(f(x))
  | None => None
  }

@inline
let flatMap = (opt, f) =>
  switch opt {
  | Some(x) => f(x)
  | None => None
  }

@inline
let getWithDefault = (opt, default) =>
  switch opt {
  | Some(x) => x
  | None => default
  }

@inline
let orElse = (opt, other) =>
  switch opt {
  | Some(_) as some => some
  | None => other
  }

@inline
let isSome = x =>
  switch x {
  | Some(_) => true
  | None => false
  }

@inline
let isNone = x => x == None

let eq = (a, b, f) =>
  switch a {
  | Some(a) =>
    switch b {
    | None => false
    | Some(b) => f(a, b)
    }
  | None => b == None
  }

let cmp = (a, b, f) =>
  switch (a, b) {
  | (Some(a), Some(b)) => f(a, b)
  | (None, Some(_)) => -1
  | (Some(_), None) => 1
  | (None, None) => 0
  }

let cmpU = cmp
let eqU = eq
let flatMapU = flatMap
let forEachU = forEach
let keepU = keep
let mapU = map
let mapWithDefaultU = mapWithDefault
