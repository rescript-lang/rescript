// Classes of a directory that Dir.res names with "." and Up.res with "..",
// from another directory. The externals are relative too, so they are called
// through their modules.

@unboxed
type value =
  | Ring(Dir.ring)
  | Plain({"plain": bool})

@unboxed
type upValue =
  | Ring(Up.ring)
  | Plain({"plain": bool})

let kind = (value: value) =>
  switch value {
  | Ring(_) => "ring"
  | Plain(_) => "plain"
  }

let upKind = (value: upValue) =>
  switch value {
  | Ring(_) => "ring"
  | Plain(_) => "plain"
  }

let kinds = [
  kind(Ring(Dir.makeRing())),
  kind(Plain({"plain": true})),
  upKind(Ring(Up.makeRing())),
  upKind(Plain({"plain": true})),
]
