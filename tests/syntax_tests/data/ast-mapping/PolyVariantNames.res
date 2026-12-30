let a = #"a\nb"
let b = #"\"q\""(1)
let c = #"\u0041"
let d = #\"Quoted-identifier"
let e = #\"a\nb"

let read = value =>
  switch value {
  | #"a\nb" => 0
  | #"\"q\""(n) => n
  | #"\u0041" => 2
  }

type t = [#"a\nb" | #"\"q\""(int) | #"\u0041"]
type u = [< #"a\nb" | #A > #"a\nb"]
