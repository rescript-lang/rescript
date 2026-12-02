type payload = {
  label: string,
  count: int,
}

let multiply = (left, right) => left * right

let pipeThrough = (value, fn) => value->fn(2)

let describe = payload =>
  switch payload.count {
  | 0 => payload.label ++ ":empty"
  | count => payload.label ++ ":" ++ Int.toString(count)
  }

let unicodeLabel = "helper 한글 🌏"

let fail = () => JsError.throwWithMessage("helper source map")

let value = pipeThrough(21, multiply)

type maybeLabel = {label: Nullable.t<string>}

// The two reads of `value.label` have different source locations, which
// must not stop `value.label == null` from being printed with source maps
let isMissing = (value: maybeLabel) =>
  String.make(value.label === Nullable.null || value.label === Nullable.undefined)
