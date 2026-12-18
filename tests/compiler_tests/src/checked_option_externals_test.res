// An external with @checked(name) returns `undefined` for a missing value,
// so it cannot tell that from a present value that is `None`. Where the
// result could be such a nested option, the compiler calls `name` instead.
// https://github.com/rescript-lang/rescript/issues/9233
open Mocha
open Test_utils

// Declared here, so that a use in this module finds the checked value by name.
@get_index @checked(lookupChecked) external lookup: (dict<'a>, string) => option<'a> = ""
let lookupChecked = (dict, key) => dict->Dict.has(key) ? Some(dict->Dict.getUnsafe(key)) : None

// A payload that cannot be undefined keeps the plain JS access.
let plainGet = (array: array<int>) => array->Array.get(0)
let plainDictGet = (dict: dict<string>) => dict->Dict.get("k")
let plainMapGet = (map: Map.t<string, int>) => map->Map.get("k")

// A type variable could be an option, so it is checked.
let firstOf = (array: array<'a>) => array->Array.get(0)

describe(__MODULE__, () => {
  test("Array.shift and Array.pop of a None element", () => {
    let array = [None, Some(1), None]
    eq(__LOC__, array->Array.shift, Some(None))
    eq(__LOC__, array->Array.pop, Some(None))
    eq(__LOC__, array->Array.pop, Some(Some(1)))
    eq(__LOC__, array->Array.pop, None)
    eq(__LOC__, array->Array.shift, None)
  })

  test("Array.get and Array.at", () => {
    let array = [None, Some(1)]
    eq(__LOC__, array->Array.get(0), Some(None))
    eq(__LOC__, array->Array.get(1), Some(Some(1)))
    eq(__LOC__, array->Array.get(2), None)
    eq(__LOC__, array->Array.get(-1), None)
    eq(__LOC__, array->Array.at(0), Some(None))
    eq(__LOC__, array->Array.at(-2), Some(None))
    eq(__LOC__, array->Array.at(-1), Some(Some(1)))
    eq(__LOC__, array->Array.at(-3), None)
    eq(__LOC__, array->Array.at(2), None)
  })

  test("Array.find and its variants", () => {
    let array = [Some(1), None, Some(2), None]
    eq(__LOC__, array->Array.find(Option.isNone), Some(None))
    eq(__LOC__, array->Array.findWithIndex((x, i) => i > 1 && x->Option.isNone), Some(None))
    eq(__LOC__, array->Array.findLast(Option.isNone), Some(None))
    eq(__LOC__, array->Array.findLastWithIndex((x, i) => i < 2 && x->Option.isNone), Some(None))
    eq(__LOC__, array->Array.find(x => x == Some(2)), Some(Some(2)))
    eq(__LOC__, array->Array.find(x => x == Some(3)), None)
    eq(__LOC__, array->Array.findLast(x => x == Some(3)), None)
  })

  test("Dict.get, Map.get and WeakMap.get of a None value", () => {
    let dict = Dict.fromArray([("k", None)])
    eq(__LOC__, dict->Dict.get("k"), Some(None))
    eq(__LOC__, dict->Dict.get("missing"), None)

    let map: Map.t<string, option<int>> = Map.make()
    map->Map.set("k", None)
    eq(__LOC__, map->Map.get("k"), Some(None))
    eq(__LOC__, map->Map.get("missing"), None)

    let weakMap: WeakMap.t<dict<int>, option<int>> = WeakMap.make()
    let key = Dict.make()
    weakMap->WeakMap.set(key, None)->ignore
    eq(__LOC__, weakMap->WeakMap.get(key), Some(None))
    eq(__LOC__, weakMap->WeakMap.get(Dict.make()), None)
  })

  test("a unit value is undefined too", () => {
    let map: Map.t<string, unit> = Map.make()
    map->Map.set("k", ())
    eq(__LOC__, map->Map.get("k"), Some())
    eq(__LOC__, map->Map.get("missing"), None)
  })

  test("generic, first-class and locally declared uses", () => {
    eq(__LOC__, firstOf([None, Some(1)]), Some(None))
    eq(__LOC__, firstOf(([]: array<option<int>>)), None)

    let get = Array.get
    eq(__LOC__, get([None], 0), Some(None))
    eq(__LOC__, [0, 1]->Array.map(i => [None]->Array.get(i)), [Some(None), None])

    let dict = Dict.fromArray([("k", None)])
    eq(__LOC__, dict->lookup("k"), Some(None))
    eq(__LOC__, dict->lookup("missing"), None)
  })

  test("a payload that cannot be undefined", () => {
    eq(__LOC__, plainGet([1]), Some(1))
    eq(__LOC__, plainGet([]), None)
    eq(__LOC__, plainDictGet(Dict.fromArray([("k", "v")])), Some("v"))
    eq(__LOC__, plainDictGet(Dict.make()), None)
    eq(__LOC__, plainMapGet(Map.fromArray([("k", 1)])), Some(1))
    eq(__LOC__, plainMapGet(Map.make()), None)
  })
})
