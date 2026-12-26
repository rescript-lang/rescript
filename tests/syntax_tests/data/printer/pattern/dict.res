let someDict = dict{
  "one": "one",
}

let dict{"one": ?one} = someDict

let foo = () => {
  let _ = switch someDict {
  // Comment here
  | dict{
      // Comment above the pattern
      "one":
        // Comment right in the pattern
        "one",
    } =>
    Console.log("one")
  | _ => Console.log("not one")
  }

  let _ = switch someDict {
  | dict{
      // foo
      "one": "one",
      // bar
      "twoooooooooo": 2,
      // baz
      "three": 3,
      "fooooour": 4,
      "fiiiive": 5,
    } =>
    Console.log("one")
  | _ => Console.log("not one")
  }

  let _ = switch someDict {
  | dict{
      /* foo */
      /* baz */ "one": "one",
      /* bar */
      /* baz */ "twoooooooooo": 2,
      /* baz */
      /* baz */ "three": 3,
      "fooooour": 4,
      "fiiiive": 5,
    } =>
    Console.log("one")
  | _ => Console.log("not one")
  }
}

// A dict pattern is laid out as its own group
let _ = switch someDict {
| dict{
    "a": x,
    "b": y,
  } | dict{"c": x, "d": y} => x
| _ => 0
}

// Keys keep the spelling of their escapes
let _ = switch someDict {
| dict{"a\nb": x} | dict{"\"q\"": x, "\u0041": ?None} => x
| dict{"\\": x, "é": _} => x
| _ => 0
}
