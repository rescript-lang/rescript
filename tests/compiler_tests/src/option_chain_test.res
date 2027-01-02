// Chains of Option helpers compile like the switch they stand for: each
// helper's test of the option moves into the branches of the helper before
// it. Many chains below are followed by a hand-written switch, their twin,
// and the tests check that both give the same result for every input.

type user = {name: string, email: option<string>, age: option<int>}

let nameLength = (user: option<user>) =>
  user->Option.map(u => String.length(u.name))->Option.getOr(0)

let nameLengthSwitch = (user: option<user>) =>
  switch user {
  | Some(u) => String.length(u.name)
  | None => 0
  }

let nextAge = (user: option<user>) =>
  user->Option.flatMap(u => u.age)->Option.map(age => age + 1)->Option.getOr(0)

let nextAgeSwitch = (user: option<user>) =>
  switch user {
  | Some(u) =>
    switch u.age {
    | Some(age) => age + 1
    | None => 0
    }
  | None => 0
  }

let hasText = (s: option<string>) =>
  s->Option.map(String.trim)->Option.filter(t => t !== "")->Option.isSome

let hasTextSwitch = (s: option<string>) =>
  switch s {
  | Some(s) => String.trim(s) !== ""
  | None => false
  }

let doubledNumber = (s: option<string>) =>
  s->Option.map(String.trim)->Option.flatMap(t => Int.fromString(t))->Option.mapOr(0, n => n * 2)

let doubledNumberSwitch = (s: option<string>) =>
  switch s {
  | Some(s) =>
    switch Int.fromString(String.trim(s)) {
    | Some(n) => n * 2
    | None => 0
    }
  | None => 0
  }

// The payload of the outer option is itself an option: Some(None) is a Some.
let flatten = (x: option<option<int>>) => x->Option.flatMap(o => o)->Option.getOr(-1)

let flattenSwitch = (x: option<option<int>>) =>
  switch x {
  | Some(Some(v)) => v
  | Some(None) | None => -1
  }

let inner = (x: option<option<int>>) => x->Option.map(o => o)->Option.getOr(None)

let innerSwitch = (x: option<option<int>>) =>
  switch x {
  | Some(o) => o
  | None => None
  }

// Longer chains. The default string is copied into three branches.
let emailDomain = (user: option<user>) =>
  user
  ->Option.flatMap(u => u.email)
  ->Option.map(String.trim)
  ->Option.flatMap(e => e->String.split("@")->Array.get(1))
  ->Option.filter(d => d !== "")
  ->Option.map(String.toLowerCase)
  ->Option.getOr("unknown")

type point = {x: float, y: float}

let decodePoint = (json: dict<JSON.t>) =>
  json
  ->Dict.get("x")
  ->Option.flatMap(JSON.Decode.float)
  ->Option.flatMap(x =>
    json->Dict.get("y")->Option.flatMap(JSON.Decode.float)->Option.map(y => {x, y})
  )

let port = (env: dict<string>) =>
  env
  ->Dict.get("PORT")
  ->Option.flatMap(s => Int.fromString(s))
  ->Option.filter(p => p > 0 && p < 65536)
  ->Option.getOr(8080)

let isAdult = (user: option<user>) =>
  user->Option.flatMap(u => u.age)->Option.filter(a => a >= 18)->Option.isSome

let greetings = []

let greet = (user: option<user>) =>
  user
  ->Option.map(u => String.trim(u.name))
  ->Option.filter(n => n !== "")
  ->Option.forEach(n => greetings->Array.push("Hello, " ++ n))

// A tuple default would be needed in two branches. It is not copied, so
// the last test stays and the tuple is built only when it is needed.
let pair = (user: option<user>) =>
  user->Option.flatMap(u => u.age)->Option.map(a => (a, "age"))->Option.getOr((0, "none"))

// Effects run once each, in the order of the chain. The default is an
// argument of the last helper, so it runs after the chain.
let log: array<string> = []
let say = (s: string) => log->Array.push(s)

let effects = (x: option<int>) =>
  x
  ->Option.map(v => {
    say("map")
    v + 1
  })
  ->Option.flatMap(v => {
    say("flatMap")
    v > 2 ? Some(v) : None
  })
  ->Option.filter(v => {
    say("filter")
    v < 10
  })
  ->Option.getOr({
    say("default")
    0
  })

// A known Some whose payload has an effect: the test is gone, the effect stays.
let someIsSome = (v: int) =>
  Some({
    say("payload")
    v
  })
  ->Option.map(v => v + 1)
  ->Option.isSome

// An external is read before its arguments run. Here the payload installs
// the external, so the payload must run before the call reads it.
@val external installedInc: int => int = "optionChainTestInc"

@val external installedLength: array<option<int>> => int = "optionChainTestLength"

let install: unit => int = %raw(`function () {
  globalThis.optionChainTestInc = x => x + 1;
  globalThis.optionChainTestLength = a => a.length;
  return 1
}`)

let uninstall: unit => unit = %raw(`function () {
  delete globalThis.optionChainTestInc;
  delete globalThis.optionChainTestLength
}`)

let externalAfterPayload = (x: option<int>) =>
  x->Option.map(_ => install())->Option.map(v => installedInc(v))->Option.getOr(0)

// The same when the folded chain is inside the argument. In a negation, the
// default runs before the external is read: `install(); return
// optionChainTestInc(-2 | 0)`
let externalAfterNegatedDefault = () => installedInc(-(Some(2)->Option.getOr(install())))

// A fallback after a constant element: the fold leaves `(install(), 2)`
// there, which runs before the external is read since only a constant comes
// before it: `install(); return optionChainTestLength([undefined, 2])`
let externalAfterFallbackInArray = () =>
  installedLength([None, Some(2)->Option.orElse(Some(install()))])

// In an array literal, the conditional with the payload is bound first
let externalAfterPayloadInArray = (x: option<int>, y) =>
  installedLength([
    x
    ->Option.map(v => {
      ignore(install())
      v
    })
    ->Option.orElse(y),
  ])

// A payload that is undefined although its type says it can't be takes the
// Some branch, as in the switch.
let unsafeGet = (x: option<int>, a: array<string>) =>
  x->Option.map(i => a->Array.getUnsafe(i))->Option.getOr("default")

let unsafeGetSwitch = (x: option<int>, a: array<string>) =>
  switch x {
  | Some(i) => a->Array.getUnsafe(i)
  | None => "default"
  }

// A later helper runs on such a payload too, as in the switch. Here it
// reads a field of undefined and throws.
type cell = {a: int}
let cells: array<cell> = []

let unsafeField = (x: option<int>) =>
  x->Option.map(i => cells->Array.getUnsafe(i))->Option.map(r => r.a)

let unsafeFieldSwitch = (x: option<int>) =>
  switch x {
  | Some(i) => Some(Array.getUnsafe(cells, i).a)
  | None => None
  }

// The option is built by a switch on a variant, an int or a string. Each
// case moves its own test.
type color = Red | Green | Blue

let variantSwitch = (c: color, f: unit => int) =>
  switch c {
  | Red => Some(f())
  | Green | Blue => None
  }
  ->Option.map(v => v + 1)
  ->Option.getOr(0)

let variantSwitchSwitch = (c: color, f: unit => int) =>
  switch c {
  | Red => f() + 1
  | Green | Blue => 0
  }

let intSwitch = (k: int, f: unit => int) =>
  switch k {
  | 0 => Some(f())
  | 1 => None
  | 2 => None
  | _ => None
  }
  ->Option.map(v => v + 1)
  ->Option.getOr(0)

let intSwitchSwitch = (k: int, f: unit => int) =>
  switch k {
  | 0 => f() + 1
  | _ => 0
  }

let stringSwitch = (s: string, f: unit => int) =>
  switch s {
  | "a" => Some(f())
  | "b" => None
  | _ => None
  }
  ->Option.map(v => v + 1)
  ->Option.getOr(0)

let stringSwitchSwitch = (s: string, f: unit => int) =>
  switch s {
  | "a" => f() + 1
  | _ => 0
  }

// A branch that throws gives no option, so it stays as it is. The fold
// allows one branch that ends in an option it does not know. A branch that
// throws does not count as one, so the None branch may end in b.
exception Negative

let throwing = (x: option<int>, b: option<int>) =>
  switch x {
  | Some(v) if v > 0 => Some(v)
  | Some(_) => throw(Negative)
  | None => b
  }->Option.getOr(0)

let throwingSwitch = (x: option<int>, b: option<int>) =>
  switch x {
  | Some(v) if v > 0 => v
  | Some(_) => throw(Negative)
  | None =>
    switch b {
    | Some(w) => w
    | None => 0
    }
  }

// The default case is shared by several patterns and too large to copy,
// so the switch reaches it by a jump. The test moves into it once.
let sharedDefault = (u: option<user>, g: int => unit) =>
  switch u {
  | Some({email: Some(e), age: Some(a)}) => Some(String.length(e) + a)
  | _ =>
    g(1)
    g(2)
    None
  }->Option.getOr(0)

let sharedDefaultSwitch = (u: option<user>, g: int => unit) =>
  switch u {
  | Some({email: Some(e), age: Some(a)}) => String.length(e) + a
  | _ =>
    g(1)
    g(2)
    0
  }

// orElse ends in the tested option itself, or in another option that is
// tested there. getOr's Some side is the payload of the tested option,
// which is a variable in each branch, so it may be copied into both.
let orElse = (a: option<int>, b: option<int>) => a->Option.orElse(b)->Option.getOr(0)

let orElseSwitch = (a: option<int>, b: option<int>) =>
  switch a {
  | Some(x) => x
  | None =>
    switch b {
    | Some(y) => y
    | None => 0
    }
  }

let orElseTwice = (a: option<int>, b: option<int>, c: option<int>) =>
  a->Option.orElse(b)->Option.orElse(c)->Option.getOr(0)

let orElseTwiceSwitch = (a: option<int>, b: option<int>, c: option<int>) =>
  switch a {
  | Some(x) => x
  | None =>
    switch b {
    | Some(y) => y
    | None =>
      switch c {
      | Some(z) => z
      | None => 0
      }
    }
  }

let orElseIsSome = (a: option<int>, b: option<int>) => a->Option.orElse(b)->Option.isSome

// A helper after orElse whose Some arm is not copied into each option: the
// option is chosen first, and `x + 1` appears once in the output
let orElseMapOr = (a: option<int>, b: option<int>) =>
  a->Option.orElse(b)->Option.mapOr(0, x => x + 1)

let orElseNested = (a: option<option<int>>, b: option<option<int>>) =>
  a->Option.orElse(b)->Option.getOr(None)

let orElseNestedSwitch = (a: option<option<int>>, b: option<option<int>>) =>
  switch a {
  | Some(x) => x
  | None =>
    switch b {
    | Some(y) => y
    | None => None
    }
  }

// The argument of orElse runs before a is tested, as in any call.
let orElseEffect = (a: option<int>, b: option<int>) =>
  a
  ->Option.orElse({
    say("other")
    b
  })
  ->Option.getOr(0)

// The switch ends in two options the fold does not know, a and b. Folding
// would test each where it is and copy the test of c into both. So the
// switch keeps its temporary, and the test of c is there once.
let orElseAfterSwitch = (k: int, a: option<int>, b: option<int>, c: option<int>) =>
  switch k {
  | 0 => None
  | 1 => a
  | _ => b
  }
  ->Option.orElse(c)
  ->Option.getOr(0)

let orElseAfterSwitchSwitch = (k: int, a: option<int>, b: option<int>, c: option<int>) => {
  let o = switch k {
  | 0 => None
  | 1 => a
  | _ => b
  }
  switch o {
  | Some(x) => x
  | None =>
    switch c {
    | Some(z) => z
    | None => 0
    }
  }
}

// A constant Some is known too.
let constSomes = (s: string) =>
  switch s {
  | "a" => Some(1)
  | "b" => Some(2)
  | _ => None
  }->Option.getOr(0)

let constSomesSwitch = (s: string) =>
  switch s {
  | "a" => 1
  | "b" => 2
  | _ => 0
  }

// A constant Some(None) or Some() is boxed, so it is tested where it is.
// Some(Some(1)) is not boxed, so it is known to be a Some.
let boxedConst = (s: string) =>
  switch s {
  | "a" => Some(None)
  | "b" => Some(Some(1))
  | _ => None
  }->Option.getOr(Some(0))

let boxedConstSwitch = (s: string) =>
  switch s {
  | "a" => None
  | "b" => Some(1)
  | _ => Some(0)
  }

let boxedConstIsSome = (s: string) =>
  switch s {
  | "a" => Some(None)
  | _ => None
  }->Option.isSome

let boxedConstIsSomeSwitch = (s: string) => s == "a"

let unitConstIsSome = (k: bool) => (k ? Some() : None)->Option.isSome

// The payloads may be options themselves.
let polyChain = (a: option<'a>, f: 'a => 'b, b: option<'b>, d: 'b) =>
  a->Option.map(f)->Option.orElse(b)->Option.getOr(d)

let polyChainSwitch = (a: option<'a>, f: 'a => 'b, b: option<'b>, d: 'b) =>
  switch a {
  | Some(x) => f(x)
  | None =>
    switch b {
    | Some(y) => y
    | None => d
    }
  }

// map builds its Some with Some(f(x)) boxed, as the payload may be an
// option. orElse keeps that Some as it is.
let polyOrElse = (a: option<'a>, f: 'a => 'b, b: option<'b>) => a->Option.map(f)->Option.orElse(b)

let polyOrElseSwitch = (a: option<'a>, f: 'a => 'b, b: option<'b>) =>
  switch a {
  | Some(x) => Some(f(x))
  | None => b
  }

open Mocha
open Test_utils

describe(__MODULE__, () => {
  test("chains equal their switches", () => {
    let users = [
      None,
      Some({name: "ann", email: None, age: None}),
      Some({name: "bo", email: None, age: Some(3)}),
    ]
    users->Array.forEach(
      u => {
        eq(__LOC__, nameLength(u), nameLengthSwitch(u))
        eq(__LOC__, nextAge(u), nextAgeSwitch(u))
      },
    )
    let strings = [None, Some(" "), Some(" 12 "), Some("x")]
    strings->Array.forEach(
      s => {
        eq(__LOC__, hasText(s), hasTextSwitch(s))
        eq(__LOC__, doubledNumber(s), doubledNumberSwitch(s))
      },
    )
    let nested = [None, Some(None), Some(Some(4))]
    nested->Array.forEach(
      x => {
        eq(__LOC__, flatten(x), flattenSwitch(x))
        eq(__LOC__, inner(x), innerSwitch(x))
      },
    )
  })

  test("longer chains", () => {
    let ann = Some({name: " ann ", email: Some(" Ann@Example.COM "), age: Some(20)})
    let bo = Some({name: " ", email: Some("bo"), age: Some(7)})
    let cy = Some({name: "cy", email: Some("cy@"), age: None})
    eq(
      __LOC__,
      [ann, bo, cy, None]->Array.map(emailDomain),
      ["example.com", "unknown", "unknown", "unknown"],
    )
    eq(__LOC__, [ann, bo, cy, None]->Array.map(isAdult), [true, false, false, false])
    eq(
      __LOC__,
      [ann, bo, cy, None]->Array.map(pair),
      [(20, "age"), (7, "age"), (0, "none"), (0, "none")],
    )
    [ann, bo, cy, None]->Array.forEach(greet)
    eq(__LOC__, greetings, ["Hello, ann", "Hello, cy"])
    eq(
      __LOC__,
      [dict{"PORT": "3000"}, dict{"PORT": "0"}, dict{"PORT": "x"}, dict{}]->Array.map(port),
      [3000, 8080, 8080, 8080],
    )
    eq(__LOC__, decodePoint(dict{"x": JSON.Number(1.), "y": JSON.Number(2.)}), Some({x: 1., y: 2.}))
    eq(__LOC__, decodePoint(dict{"x": JSON.Number(1.), "y": JSON.String("2")}), None)
    eq(__LOC__, decodePoint(dict{"y": JSON.Number(2.)}), None)
  })

  test("effects run once, in order", () => {
    let run = x => {
      log->Array.splice(~start=0, ~remove=log->Array.length, ~insert=[])
      let r = effects(x)
      (r, log->Array.copy)
    }
    eq(__LOC__, run(None), (0, ["default"]))
    eq(__LOC__, run(Some(0)), (0, ["map", "flatMap", "default"]))
    eq(__LOC__, run(Some(5)), (6, ["map", "flatMap", "filter", "default"]))
    eq(__LOC__, run(Some(20)), (0, ["map", "flatMap", "filter", "default"]))
    log->Array.splice(~start=0, ~remove=log->Array.length, ~insert=[])
    eq(__LOC__, someIsSome(1), true)
    eq(__LOC__, log, ["payload"])
  })

  test("an external is read after the payload that installs it", () => {
    uninstall()
    eq(__LOC__, externalAfterPayload(Some(1)), 2)
    uninstall()
    eq(__LOC__, externalAfterPayload(None), 0)
    uninstall()
    eq(__LOC__, externalAfterNegatedDefault(), -1)
    uninstall()
    eq(__LOC__, externalAfterPayloadInArray(Some(1), None), 1)
    uninstall()
    eq(__LOC__, externalAfterFallbackInArray(), 2)
  })

  test("an undefined payload takes the Some branch", () => {
    eq(__LOC__, unsafeGet(Some(5), []), unsafeGetSwitch(Some(5), []))
    eq(__LOC__, unsafeGet(Some(5), []), %raw(`undefined`))
    eq(__LOC__, unsafeGet(Some(0), ["a"]), "a")
    eq(__LOC__, unsafeGet(None, []), "default")
    throws(__LOC__, () => unsafeField(Some(5)))
    throws(__LOC__, () => unsafeFieldSwitch(Some(5)))
    eq(__LOC__, unsafeField(None), None)
  })

  test("switches equal their switches", () => {
    let f = () => 41
    [Red, Green, Blue]->Array.forEach(
      c => eq(__LOC__, variantSwitch(c, f), variantSwitchSwitch(c, f)),
    )
    eq(__LOC__, variantSwitch(Red, f), 42)
    [0, 1, 2, 3, -1]->Array.forEach(k => eq(__LOC__, intSwitch(k, f), intSwitchSwitch(k, f)))
    eq(__LOC__, intSwitch(0, f), 42)
    ["a", "b", "c"]->Array.forEach(s => eq(__LOC__, stringSwitch(s, f), stringSwitchSwitch(s, f)))
    eq(__LOC__, stringSwitch("a", f), 42)
    [None, Some(3)]->Array.forEach(
      x => [None, Some(4)]->Array.forEach(b => eq(__LOC__, throwing(x, b), throwingSwitch(x, b))),
    )
    eq(__LOC__, (throwing(Some(3), None), throwing(None, Some(4)), throwing(None, None)), (3, 4, 0))
    eq(
      __LOC__,
      try throwing(Some(-1), None) catch {
      | Negative => -1
      },
      -1,
    )
    let calls = []
    let g = i => calls->Array.push(i)
    let users = [
      None,
      Some({name: "a", email: Some("ab"), age: Some(3)}),
      Some({name: "b", email: None, age: Some(3)}),
      Some({name: "c", email: Some("c"), age: None}),
    ]
    users->Array.forEach(u => eq(__LOC__, sharedDefault(u, g), sharedDefaultSwitch(u, g)))
    eq(__LOC__, users->Array.map(u => sharedDefault(u, g)), [0, 5, 0, 0])
    eq(__LOC__, calls->Array.length, 18)
  })
  test("orElse chains equal their switches", () => {
    let opts = [None, Some(0), Some(5)]
    opts->Array.forEach(
      a =>
        opts->Array.forEach(
          b => {
            eq(__LOC__, orElse(a, b), orElseSwitch(a, b))
            eq(__LOC__, orElseIsSome(a, b), Option.isSome(a) || Option.isSome(b))
            eq(
              __LOC__,
              orElseMapOr(a, b),
              switch (a, b) {
              | (Some(x), _) | (None, Some(x)) => x + 1
              | (None, None) => 0
              },
            )
            opts->Array.forEach(c => eq(__LOC__, orElseTwice(a, b, c), orElseTwiceSwitch(a, b, c)))
          },
        ),
    )
    let nested = [None, Some(None), Some(Some(4))]
    nested->Array.forEach(
      a => nested->Array.forEach(b => eq(__LOC__, orElseNested(a, b), orElseNestedSwitch(a, b))),
    )
    let run = (a, b) => {
      log->Array.splice(~start=0, ~remove=log->Array.length, ~insert=[])
      let r = orElseEffect(a, b)
      (r, log->Array.copy)
    }
    eq(__LOC__, run(Some(1), Some(2)), (1, ["other"]))
    eq(__LOC__, run(None, Some(2)), (2, ["other"]))
    eq(__LOC__, run(None, None), (0, ["other"]))
    [0, 1, 2]->Array.forEach(
      k =>
        [None, Some(1)]->Array.forEach(
          a =>
            [None, Some(2)]->Array.forEach(
              b =>
                [None, Some(3)]->Array.forEach(
                  c =>
                    eq(__LOC__, orElseAfterSwitch(k, a, b, c), orElseAfterSwitchSwitch(k, a, b, c)),
                ),
            ),
        ),
    )
  })

  test("constant and boxed options equal their switches", () => {
    ["a", "b", "c"]->Array.forEach(
      s => {
        eq(__LOC__, constSomes(s), constSomesSwitch(s))
        eq(__LOC__, boxedConst(s), boxedConstSwitch(s))
        eq(__LOC__, boxedConstIsSome(s), boxedConstIsSomeSwitch(s))
      },
    )
    eq(__LOC__, (constSomes("a"), constSomes("b"), constSomes("c")), (1, 2, 0))
    eq(__LOC__, (boxedConst("a"), boxedConstIsSome("a")), (None, true))
    eq(__LOC__, (unitConstIsSome(true), unitConstIsSome(false)), (true, false))
    let nested = [None, Some(None), Some(Some(0))]
    let fs = [x => x, _ => None]
    fs->Array.forEach(
      f =>
        nested->Array.forEach(
          a =>
            nested->Array.forEach(
              b => eq(__LOC__, polyChain(a, f, b, Some(9)), polyChainSwitch(a, f, b, Some(9))),
            ),
        ),
    )
    eq(__LOC__, polyChain(Some(None), x => x, Some(Some(1)), Some(9)), None)
    fs->Array.forEach(
      f =>
        nested->Array.forEach(
          a =>
            nested->Array.forEach(b => eq(__LOC__, polyOrElse(a, f, b), polyOrElseSwitch(a, f, b))),
        ),
    )
    eq(__LOC__, polyOrElse(Some(None), x => x, Some(Some(1))), Some(None))
  })
})
