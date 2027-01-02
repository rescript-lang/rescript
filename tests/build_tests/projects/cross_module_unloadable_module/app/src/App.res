// PMod.f names QMod, from a package app does not depend on: called.
let viaQ = PMod.f(2)
// PMod.k names no other module: inlined.
let local = PMod.k(2)
// PMod.preload and PMod.load import QMod dynamically: called too.
let preloaded = PMod.preload()
let loaded = PMod.load()
