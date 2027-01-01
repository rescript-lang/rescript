let x = Some(true)

let _ff = {
  "one": switch x {
  | Some(true) => "hello"
  // |
  //   ^com
  | _ => ""
  },
}

@val external settable: {@set "one": int, @set "two": int} = "settable"

// settable["o"] = 1
//            ^com

let escaped = {"a\nb": {"\"q\"": 1}, "\\": 2}

// escaped["a
//           ^com

// escaped["a\
//            ^com

// escaped["a\u000ab"]["
//                      ^com

// escaped.
//         ^com
