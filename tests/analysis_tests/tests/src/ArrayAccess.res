type item = {name: string, count: int}

let items = [{name: "a", count: 1}]
let index = 0

// switch items[0] { | Some({na}) => () }
//                             ^com

// items[ind
//          ^com

// items[0] = {n
//              ^com

let first = items[0]
//               ^hov

items[0] = {name: "b", count: 2}
//   ^hov

// items[0
//       ^she

module Shadowed = {
  module Array = {
    let get = (_, i) => i
  }

  // switch items[0] { | Some({na}) => () }
  //                             ^com

  let first = items[0]
  //               ^hov
}
