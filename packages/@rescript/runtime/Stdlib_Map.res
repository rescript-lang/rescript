@instanceOf("Map")
type t<'k, 'v>

external asIterable: t<'k, 'v> => Stdlib_Iterable.t<('k, 'v)> = "%identity"

@new external make: unit => t<'k, 'v> = "Map"
@new external fromArray: array<('k, 'v)> => t<'k, 'v> = "Map"

@new
external fromIterable: Stdlib_Iterable.t<('k, 'v)> => t<'k, 'v> = "Map"

@get external size: t<'k, 'v> => int = "size"

@inline
let isEmpty = map => map->size === 0

@send external clear: t<'k, 'v> => unit = "clear"

@send external forEach: (t<'k, 'v>, 'v => unit) => unit = "forEach"
@send external forEachWithKey: (t<'k, 'v>, ('v, 'k) => unit) => unit = "forEach"

@send @checked(getChecked) external get: (t<'k, 'v>, 'k) => option<'v> = "get"
@send external has: (t<'k, 'v>, 'k) => bool = "has"
@send external getUnsafe: (t<'k, 'v>, 'k) => 'v = "get"
let getChecked = (map, key) => map->has(key) ? Some(map->getUnsafe(key)) : None
@send external set: (t<'k, 'v>, 'k, 'v) => unit = "set"
@send external delete: (t<'k, 'v>, 'k) => bool = "delete"

@send external keys: t<'k, 'v> => Stdlib_IteratorObject.t<'k, unit, unknown> = "keys"
@send external values: t<'k, 'v> => Stdlib_IteratorObject.t<'v, unit, unknown> = "values"

@send
external entries: t<'k, 'v> => Stdlib_IteratorObject.t<('k, 'v), unit, unknown> = "entries"

external ignore: t<'k, 'v> => unit = "%ignore"
