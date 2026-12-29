// The name of an external can be a keyword where JavaScript reads it as a
// value or, called with an argument, as an operator.
open Mocha
open Test_utils

@val external typeof: 'a => string = "typeof"
@val external void: 'a => unit = "void"
@val external delete: 'a => bool = "delete"
@val external import_: string => promise<{"basename": string => string}> = "import"
@val external null: Null.t<int> = "null"
type operator = string => string
@val external typeofAlias: operator = "typeof"
// Only its field `meta` can be read.
external import: {"meta": {"url": string}} = "import"
@val external url: string = "import.meta.url"

@scope("globalThis") @val external globalClass: option<int> = "class"

@val external itAsync: (string, unit => promise<unit>) => unit = "it"

describe(__MODULE__, () => {
  test("operators", () => {
    eq(__LOC__, typeof("a"), "string")
    eq(__LOC__, void(1), ())
    let dict = dict{"a": 1}
    eq(__LOC__, delete(dict->Dict.getUnsafe("a")), true)
    eq(__LOC__, dict->Dict.get("a"), None)
  })
  itAsync("import", async () => {
    let path = await import_("node:path")
    eq(__LOC__, path["basename"]("a/b.txt"), "b.txt")
  })
  test("values", () => {
    eq(__LOC__, null, Null.null)
    eq(__LOC__, url->String.endsWith("external_keyword_name_test.mjs"), true)
    eq(__LOC__, typeofAlias("a"), "string")
    eq(__LOC__, import["meta"]["url"], url)
    eq(__LOC__, globalClass, None)
  })
})
