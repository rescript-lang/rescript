@unboxed
type t = A | I(int) | S(string)

@unboxed
type t2 = S2(string) | I2(float)

let i = I(42)
let i2 = I2(42.5)
let s = S("abc")
let s2 = S2("abc")

let classify = x =>
  switch x {
  | I(_) => "An integer"
  | S(s) => "A string" ++ s
  | A => "A"
  }

let classify2 = x =>
  switch x {
  | I2(_) => "A float"
  | S2(s) => "A string" ++ s
  }

@unboxed
type tt = One | Two | Object({x: int, y: string})

let w = Object({x: 10, y: ""})

let cls = x =>
  switch x {
  | One => "one"
  | Two => "two"
  | Object({y}) => "object" ++ y
  }

module ListWithTuples = {
  @unboxed
  type rec t<'a> = | @as(undefined) Empty | Cons(('a, t<'a>))
}

module ListWithObjects = {
  @unboxed
  type rec t<'a> = | @as(null) Empty | Cons({hd: 'a, tl: t<'a>})
}

let rec tuplesToObjects = (l: ListWithTuples.t<_>): ListWithObjects.t<_> =>
  switch l {
  | Empty => Empty
  | Cons((hd, tl)) => Cons({hd, tl: tuplesToObjects(tl)})
  }

let l1 = ListWithTuples.Cons((1, Cons((2, Cons((3, Empty))))))
let l2 = tuplesToObjects(l1)
Console.log2("l1", l1)
Console.log2("l2", l2)

module Truthy = {
  @unboxed
  type t = | @as(true) True | Obj({flag: bool})

  let isTrue = x =>
    switch x {
    | True => true
    | Obj({flag}) => flag
    }
}

module TwoObjects = {
  @unboxed
  type t = | @as(null) Null | Object({name: string}) | @as(undefined) Undefined

  let classify = x =>
    switch x {
    | Null => "null"
    | Object({name}) => "object" ++ name
    | Undefined => "undefined"
    }
}

module Unknown = {
  @unboxed
  type t<'a> = A | B | Unknown('a)

  let classify = x =>
    switch x {
    | A => "a"
    | B => "b"
    | Unknown(v) =>
      Console.log(x)
      "Unknown"
    }
}

module MultipleBlocks = {
  @unboxed
  type t<'a> = A | B | C | D | String(string) | Int(int) | Object({name: string})

  let classify = x =>
    switch x {
    | A => "a"
    | B => "b"
    | C => "c"
    | D => "d"
    | String(_) => "string"
    | Int(_) => "int"
    | Object({name}) => "Object" ++ name
    }
}

module OnlyBlocks = {
  @unboxed
  type t<'a> = String(string) | Int(int) | Object({name: string})

  let classify = x =>
    switch x {
    | String(_) => "string"
    | Int(_) => "int"
    | Object({name}) => "Object" ++ name
    }
}

module WithArray = {
  @unboxed
  type t<'a> = String(string) | Float(float) | Array(array<string>) | Object({name: string})

  let classify = x =>
    switch x {
    | String(_) => "string"
    | Float(_) => "int"
    | Array(_) if true => "array"
    | Array(_) => "array"
    | Object({name}) => "Object" ++ name
    }
}

module Json = {
  @unboxed
  type rec t =
    | @as(false) False
    | @as(true) True
    | @as(null) Null
    | String(string)
    | Number(float)
    | Object(dict<t>)
    | Array(array<t>)

  type tagged_t =
    | JSONFalse
    | JSONTrue
    | JSONNull
    | JSONString(string)
    | JSONNumber(float)
    | JSONObject(dict<t>)
    | JSONArray(array<t>)

  let classify = (x: t) =>
    switch x {
    | False => JSONFalse
    | True => JSONTrue
    | Null => JSONNull
    | String(s) => JSONString(s)
    | Number(n) => JSONNumber(n)
    | Object(o) => JSONObject(o)
    | Array(a) => JSONArray(a)
    }

  /* from js_json.ml
let classify  (x : t) : tagged_t =
  let ty = typeof x in
  if ty = "string" then
    JSONString (Obj.magic x)
  else if ty = "number" then
    JSONNumber (Obj.magic x )
  else if ty = "boolean" then
    if (Obj.magic x) = true then JSONTrue
    else JSONFalse
  else if (Obj.magic x) == Null.null then
    JSONNull
  else if Array.isArray x then
    JSONArray (Obj.magic x)
  else
    JSONObject (Obj.magic x)
 */
}

module TrickyNested = {
  @unboxed
  type rec t =
    | A((t, t))
    | B

  let check = (s, y) =>
    switch s {
    | A((A(x), B)) if x !== y => 41
    | _ => 42
    }
}

module OverlapString = {
  @unboxed
  type enum = One | Two | Three | FutureAddedValue(string)

  let checkEnum = e =>
    switch e {
    | One => "One!"
    | Two => "Two"
    | Three => "Threeeee"
    | FutureAddedValue(s) => "Something else..." ++ s
    }
}

module OverlapNumber = {
  @unboxed
  type enum = | @as(1.0) One | Two | Three | FutureAddedValue(float)

  let checkEnum = e =>
    switch e {
    | One => "One!"
    | Two => "Two"
    | Three => "Threeeee"
    | FutureAddedValue(_) => "Something else..."
    }
}

module OverlapObject = {
  @unboxed
  type enum = | @as(null) One | Two | Three | Object({x: int})

  let checkEnum = e =>
    switch e {
    | One => "One!"
    | Two => "Two"
    | Three => "Threeeee"
    | Object(_) => "Object..."
    }
}

module RecordIsObject = {
  // @unboxed
  // this is not allowed
  type r = {x: int}

  @unboxed
  type t = Array(array<int>) | Record(r)

  let classify = v =>
    switch v {
    | Record({x}) => x
    | Array(a) => a->Array.getUnsafe(0)
    }
}

module ArrayAndObject = {
  @unboxed
  type t = Record({x: int}) | Array(array<int>)

  let classify = v =>
    switch v {
    | Record({x}) => x
    | Array(a) => a->Array.getUnsafe(0)
    }
}

module OptionUnboxingHeuristic = {
  type hasNull = | @as(null) Null | B(int)
  let testHasNull = (x: hasNull) => Some(x)

  type hasUndefined = | @as(undefined) Undefined | B(int)
  let testHasUndefined = (x: hasUndefined) => Some(x)

  @unboxed
  type untaggedWithOptionPayload = A | B(option<string>)

  let untaggedWithOptionPayload = (x: untaggedWithOptionPayload) => Some(x)

  @unboxed
  type untaggedWithIntPayload = A | B(int)

  let untaggedWithIntPayload = (x: untaggedWithIntPayload) => Some(x)

  @unboxed
  type untaggedInlineNoOption = A | B({x: int})

  let untaggedInlineNoOptions = (x: untaggedInlineNoOption) => Some(x)

  @unboxed
  type untaggedInlineUnaryWihtExplicitOption = A | B({x: option<int>})

  let untaggedInlineUnaryWihtExplicitOption = (x: untaggedInlineUnaryWihtExplicitOption) => Some(x)

  @unboxed
  type untaggedInlineUnaryWihtImplicitOption = A | B({x?: int})

  let untaggedInlineUnaryWihtImplicitOption = (x: untaggedInlineUnaryWihtImplicitOption) => Some(x)

  @unboxed
  type untaggedInlineMultinaryOption = A | B({x: option<int>, y?: string})

  let untaggedInlineMultinaryOption = (x: untaggedInlineMultinaryOption) => Some(x)
}

module TestFunctionCase = {
  @unboxed
  type t = Array(array<int>) | Record({x: int}) | Function(int => int)

  let classify = v =>
    switch v {
    | Record({x}) => x
    | Array(a) => a->Array.getUnsafe(0)
    | Function(f) => f(3)
    }

  let ff = Function(x => x + 1)
}

module ComplexPattern = {
  @unboxed
  type rec t =
    | @as(undefined) Missing
    | @as(false) False
    | @as(true) True
    | @as(null) Null
    | String(string)
    | Number(float)
    | Object(dict<t>)
    | Array(array<t>)

  type tagged_t =
    | JSONFalse
    | JSONTrue
    | JSONNull
    | JSONString(string)
    | JSONNumber(float)
    | JSONObject(dict<t>)
    | JSONArray(array<t>)

  let someJson: t = %raw(`'[{"name": "Haan"}, {"name": "Mr"}, false]'`)->Obj.magic

  let check = s =>
    switch s {
    | Array([True, False, Array([String("My name is"), Number(10.)])]) => Console.log("yup")
    | _ => Console.log("Nope...")
    }
}

module PromiseSync = {
  type user = {name: string}

  @unboxed type value = Sync(user) | Async(promise<user>) | Name(string)

  let getUserName = async (u: value) =>
    switch u {
    | Sync(user) => user.name
    | Async(userPromise) =>
      let user = await userPromise
      user.name
    | Name(name) => name
    }

  let awaitUser = async (u: value) =>
    switch u {
    | Async(userPromise) =>
      let user = await userPromise
      user.name
    | _ => "dummy"
    }
}

module Arr = {
  type record = {userName: string}

  @unboxed
  type arr =
    | Array(array<string>)
    | String(string)
    | Promise(promise<string>)
    | Object(record)
    | @as("test") Test
    | @as(12) TestInt

  let classify = async (a: arr) =>
    switch a {
    | Array(arr) => Console.log(arr->Array.join("-"))
    | String(s) => Console.log(s)
    | Promise(p) => Console.log(await p)
    | Object({userName}) => Console.log(userName)
    | Test => Console.log("testing")
    | TestInt => Console.log(12)
    }
}

module AllInstanceofTypes = {
  type record = {userName: string}
  @instanceOf("Blob") type blob
  @instanceOf("File") type file = private blob

  @get external fileName: file => string = "name"
  @get external blobSize: blob => float = "size"

  @unboxed
  type t =
    | String(string)
    | Array(array<string>)
    | Promise(promise<string>)
    | Object(record)
    | Date(Date.t)
    | RegExp(Stdlib_RegExp.t)
    | File(file)
    | Blob(blob)
    | ArrayBuffer(ArrayBuffer.t)
    | Int8Array(Int8Array.t)
    | Int16Array(Int16Array.t)
    | Int32Array(Int32Array.t)
    | Uint8Array(Uint8Array.t)
    | Uint8ClampedArray(Uint8ClampedArray.t)
    | Uint16Array(Uint16Array.t)
    | Uint32Array(Uint32Array.t)
    | Float32Array(Float32Array.t)
    | Float64Array(Float64Array.t)
    | BigInt64Array(BigInt64Array.t)
    | BigUint64Array(BigUint64Array.t)
    | DataView(DataView.t)
    | Set(Set.t<string>)
    | Map(Map.t<string, unknown>)
    | WeakSet(WeakSet.t<string>)
    | WeakMap(WeakMap.t<string, unknown>)

  let classifyAll = async (t: t) =>
    switch t {
    | String(s) => Console.log(s)
    | Promise(p) => Console.log(await p)
    | Object({userName}) => Console.log(userName)
    | Date(date) => Console.log(date->Date.toString)
    | RegExp(re) => Console.log(re->RegExp.test("test"))
    | Array(arr) => Console.log(arr->Array.join("-"))
    | File(file) => Console.log(file->fileName)
    | Blob(blob) => Console.log(blob->blobSize)
    | ArrayBuffer(_) => Console.log("ArrayBuffer")
    | Int8Array(_) => Console.log("Int8Array")
    | Int16Array(_) => Console.log("Int16Array")
    | Int32Array(_) => Console.log("Int32Array")
    | Uint8Array(_) => Console.log("Uint8Array")
    | Uint8ClampedArray(_) => Console.log("Uint8ClampedArray")
    | Uint16Array(_) => Console.log("Uint16Array")
    | Uint32Array(_) => Console.log("Uint32Array")
    | Float32Array(_) => Console.log("Float32Array")
    | Float64Array(_) => Console.log("Float64Array")
    | BigInt64Array(_) => Console.log("BigInt64Array")
    | BigUint64Array(_) => Console.log("BigUint64Array")
    | DataView(_) => Console.log("DataView")
    | Set(_) => Console.log("Set")
    | Map(_) => Console.log("Map")
    | WeakSet(_) => Console.log("WeakSet")
    | WeakMap(_) => Console.log("WeakMap")
    }
}

module Aliased = {
  type dict = Dict.t<string>
  type fn = unit => option<string>
  @unboxed type t = Object(dict) | String(string) | Function(fn)

  let test = (t: t) => {
    switch t {
    | Object(d) => d->Dict.get("Hello")
    | String(s) => Some(s)
    | Function(fn) => fn()
    }
  }
}

module OnlyOne = {
  @unboxed type onlyOne = OnlyOne
  let onlyOne = OnlyOne
}

module MergeCases = {
  type obj = {name: string}

  @val external sideEffect: unit => int = "sideEffect"
  @val external keepGoing: unit => bool = "keepGoing"

  @unboxed
  type t =
    | Boolean(bool)
    | Object(obj)
    | Array(array<int>)
    | Date(Date.t)

  // Equivalent string actions can be shared before untagged matching is lowered.
  let shareEquivalentStringActions = x =>
    switch x {
    | Object(_) => "do not merge"
    | Array(_) => "do not merge"
    | Date(_) => "do not merge"
    | Boolean(_) => "boolean"
    }

  let can_merge = x =>
    switch x {
    | Object(_) => "merge"
    | Array(_) => "do not merge"
    | Date(_) => "do not merge"
    | Boolean(_) => "merge"
    }

  // The actions are alpha-equivalent, not merely identical constants.
  let shareAlphaEquivalentStringActions = value =>
    switch value {
    | 0 =>
      let result = sideEffect()
      (result, "shared")
    | 1 => (sideEffect(), "different")
    | 2 =>
      let result = sideEffect()
      (result, "shared")
    | _ => (sideEffect(), "fallback")
    }

  // Keep coverage for late case merging across Array.isArray, instanceof,
  // and typeof dispatch groups. Lambda.make_key deliberately rejects loops.
  let preserveDiscriminatorGroups = x =>
    switch x {
    | Object(_) =>
      while keepGoing() {
        ignore(sideEffect())
      }
    | Array(_) =>
      while keepGoing() {
        ignore(sideEffect())
      }
    | Date(_) =>
      while keepGoing() {
        ignore(sideEffect())
      }
    | Boolean(_) => ()
    }
}

module ObjectAndNull = {
  let printLength = (json: JSON.t) =>
    switch json {
    | Object(o) => Console.log2("Length: ", o->Dict.valuesToArray->Array.length)
    | _ => ()
    }
}

module RecursiveType = {
  type rec object2 = {foo: string}
  @unboxed and tagged2 = Object(object2) | Fn(unit => object2)

  let o = Object({foo: "hello"})
}
