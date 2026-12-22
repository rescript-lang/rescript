open Mocha
open Test_utils

// The JS exports, imported by name so that a missing export fails the test
@module("./inline_const_export.mjs") external int: int = "int"
@module("./inline_const_export.mjs") external str: string = "str"
@module("./inline_const_export.mjs") external flag: bool = "flag"
@module("./inline_const_export.mjs") external big: bigint = "big"
@module("./inline_const_export.mjs") external float: float = "float"
@module("./inline_const_export.mjs") external after: string = "after"

type inner = {d: int}
type nested = {c: int, v: string, @as("Inner") inner: inner, w: string}
@module("./inline_const_export.mjs") external nested: nested = "Nested"

type field = {c: int, v: string}
@module("./inline_const_export.mjs") external hidden: field = "Hidden"
@module("./inline_const_export.mjs") external reordered: field = "Reordered"
@module("./inline_const_export.mjs") external included: field = "Included"

type made = {k: int, both: (int, string)}
@module("./inline_const_export.mjs") external applied: made = "Applied"

type rec1 = {k: int}
@module("./inline_const_export.mjs") external rec1: rec1 = "Rec1"

@module("./inline_const_export_intf.mjs") external intfHidden: int = "hidden"
@module("./inline_const_export_intf.mjs") external intfKept: int = "kept"

describe(__MODULE__, () => {
  test("top-level constants are exported", () => {
    eq(__LOC__, int, 3)
    eq(__LOC__, str, "hello")
    eq(__LOC__, flag, true)
    eq(__LOC__, big, 10n)
    eq(__LOC__, float, 1.5)
    eq(__LOC__, after, "after")
    eq(__LOC__, Inline_const_export.uses, (3, "hello", true, 10n, 1.5))
  })

  test("nested modules keep their fields in place", () => {
    eq(__LOC__, nested, {c: 1, v: "v", inner: {d: 2}, w: "w"})
    eq(__LOC__, Inline_const_export.nestedUses, (1, "v", 2, "w"))
  })

  test("signatures hide and reorder constants", () => {
    eq(__LOC__, hidden, {c: 5, v: "v5"})
    eq(__LOC__, Inline_const_export.hiddenUses, (5, "v5"))
    eq(__LOC__, reordered, {v: "v6", c: 6})
  })

  test("functors, includes and aliases", () => {
    eq(__LOC__, applied, {k: 8, both: (7, "v7")})
    eq(__LOC__, included.c, 7)
    eq(__LOC__, included.v, "v7")
    eq(__LOC__, Inline_const_export.Alias.v, "v7")
  })

  test("first-class modules", () => {
    open Inline_const_export
    eq(__LOC__, unpackPlain(packed), (7, "v7"))
    eq(__LOC__, unpackS(packedS), (7, "v7"))
    // The constant is a field, so a module without it in its type has it
    eq(__LOC__, unpackPlain(module(Impl)), (7, "v7"))
  })

  test("recursive modules", () => {
    eq(__LOC__, rec1.k, 9)
    eq(__LOC__, Inline_const_export.Rec1.f(), 10)
  })

  test("the interface decides what is exported", () => {
    eq(__LOC__, intfHidden, 1)
    eq(__LOC__, intfKept, 2)
    eq(__LOC__, Inline_const_export_intf.hidden, 1)
    eq(__LOC__, Inline_const_export_intf.kept, 2)
    eq(__LOC__, Inline_const_export_intf.after, 3)
  })
})
