@unboxed
type t<+'a> = Primitive_js_extern.null<'a> =
  | Value('a)
  | @as(null) Null

external asNullable: t<'a> => Stdlib_Nullable.t<'a> = "%identity"

external null: t<'a> = "#null"

external make: 'a => t<'a> = "%identity"

external toOption: t<'a> => option<'a> = "#null_to_opt"

@inline
let fromOption: option<'a> => t<'a> = option =>
  switch option {
  | Some(x) => make(x)
  | None => null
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
  | None => throw(Invalid_argument("Null.getOrThrow: value is null"))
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
  | None => null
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
  | None => null
  }

external ignore: t<'a> => unit = "%ignore"
