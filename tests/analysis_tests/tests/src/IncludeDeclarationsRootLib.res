let x = 1
//  ^ref
type t = A | B
//       ^ref
type r = {f: int}
//        ^ref
module Make = (X: {}) => {
  let made = 1
  //  ^ref
}
