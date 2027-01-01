let zero = 0

let x = {"age": 30}
let y = {"age": 30,}
let y = {"age": 30, "name": "steve"}
let y = {"age": 30, "name": "steve",}
let z = {"\xff": 1, "\u2212": "two", "\0": zero, "\o123": "o123"}

// don't confuse with start of block expr
let x = {"age"}
let x = {"age"[0] } // doesn't make sense in practise
let x = {"age"->Console.log}
let x = {"age" ? true : false}
let x = {
  "age"->Console.log
  let foo = 1
  let bar = 2
  foo + bar
}
let x = {
  "age" ? true : false
  let foo = 1
  let bar = 2
  foo + bar
}
let x = {
  "age"[0] // doesn't make sense in practise
  let foo = 1
  let bar = 2
  foo + bar
}

// a punned name is the source of a quoted identifier
let x = {"\u0041": o["\"q\""], "a\nb"}
