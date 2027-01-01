// The names are printed as they are spelled in the source
let x = #"a\nb"(#\"Foo", #"\u0041")
//  ^ast

let f = value =>
  switch value {
  | #"a\nb"(_) => 1
  //  ^ast
  | _ => 2
  }
