type state = {count: int, scale: float, enabled: bool}
// Explicitly annotated variable patterns must retain their types in emitted TS.
let start: state = {count: 2147483647, scale: 1.0, enabled: false}
let inferredStart = {count: 0, scale: 1.0, enabled: false}
let scalar: int = 42

@module("@pocketjs/framework/solid/std")
external len: array<int> => int = "len"

let size = (values: array<int>): int => len(values)

let initial = (): state => {count: 0, scale: 1.0, enabled: false}
let increment = (x: int): int => x + 1
let half = (x: float): float => x /. 2.0

let step = (s: state): state => {
  count: increment(s.count),
  scale: half(s.scale),
  enabled: !s.enabled,
}

let read = (x: option<int>): int =>
  switch x {
  | Some(value) => value
  | None => 0
  }
