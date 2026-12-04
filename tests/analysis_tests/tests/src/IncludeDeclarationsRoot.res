// Uses through this file of members it includes are uses of the members.
include IncludeDeclarationsRootLib
include IncludeDeclarationsRootLib.Make({})
module TypeOf: module type of IncludeDeclarationsRootLib = IncludeDeclarationsRootLib
let tx = TypeOf.x
//              ^ref
// The module typed with `module type of` is a module of its own.
let td = TypeOf.x
//       ^def
