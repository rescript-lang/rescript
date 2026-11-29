@unboxed
type t<'a> = Primitive_js_extern.nullable<'a> =
  | Value('a)
  | @as(null) Null
  | @as(undefined) Undefined

external null: t<'a> = "#null"

external undefined: t<'a> = "#undefined"

external isNullable: t<'a> => bool = "#is_nullable"

external make: 'a => t<'a> = "%identity"

external toOption: t<'a> => option<'a> = "#nullable_to_opt"

@inline
let fromOption: option<'a> => t<'a> = option =>
  switch option {
  | Some(x) => make(x)
  | None => undefined
  }

let equal = (a, b, eq) => Stdlib_Option.equal(a->toOption, b->toOption, eq)

let compare = (a, b, cmp) => Stdlib_Option.compare(a->toOption, b->toOption, cmp)

@inline
let getOr = (value, default) =>
  switch value->toOption {
  | Some(x) => x
  | None => default
  }

let getOrThrow: t<'a> => 'a = value =>
  switch value->toOption {
  | Some(x) => x
  | None => throw(Invalid_argument("Nullable.getOrThrow: value is null or undefined"))
  }

external getUnsafe: t<'a> => 'a = "%identity"

@inline
let forEach = (value, f) =>
  switch value->toOption {
  | Some(x) => f(x)
  | None => ()
  }

@inline
let map = (value, f) =>
  switch value->toOption {
  | Some(x) => make(f(x))
  | None => Obj.magic(value)
  }

@inline
let mapOr = (value, default, f) =>
  switch value->toOption {
  | Some(x) => f(x)
  | None => default
  }

@inline
let flatMap = (value, f) =>
  switch value->toOption {
  | Some(x) => f(x)
  | None => Obj.magic(value)
  }

external ignore: t<'a> => unit = "%ignore"
