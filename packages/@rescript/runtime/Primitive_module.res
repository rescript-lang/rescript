module Array = Primitive_array
module Obj = Primitive_object_extern

external import: 'a => promise<'a> = "%import"

// The compiler builds the shapes (see compiler/typing/transl_recmodule.ml), so
// no constructor is used here.
@@warning("-37")

type rec shape =
  | Function
  | Module(array<(shape, string)>)
  | Value(Obj.t)

module type Empty = {}

/** The compiler calls this to create the modules of a recursive group before
    their definitions run. Until [update] fills in a function, calling it throws
    [Undefined_recursive_module].
*/
let init = (loc: (string, int, int), shape: shape) => {
  let undef_module = _ => throw(Undefined_recursive_module(loc))
  let rec loop = (shape: shape, struct_: Obj.t, idx) =>
    switch shape {
    | Function => Obj.setField(struct_, idx, Obj.magic(undef_module))
    | Module(comps) =>
      let v = Obj.repr(module({}: Empty))
      Obj.setField(struct_, idx, v)
      let len = Array.length(comps)
      for i in 0 to len - 1 {
        let (shape, name) = Array.getUnsafe(comps, i)
        loop(shape, v, name)
      }
    | Value(v) => Obj.setField(struct_, idx, v)
    }
  let res = Obj.repr(module({}: Empty))
  let dummy_name = "dummy"
  loop(shape, res, dummy_name)
  Obj.getField(res, dummy_name)
}

/** The compiler calls this once the definition [n] of a module has run, to copy
    its values into [o], the module that [init] created from the same [shape].
*/
let update = (shape: shape, o: Obj.t, n: Obj.t): unit => {
  let rec aux = (shape: shape, o, n, parent, i) =>
    switch shape {
    | Function => Obj.setField(parent, i, n)

    | Module(comps) =>
      for i in 0 to Array.length(comps) - 1 {
        let (shape, name) = Array.getUnsafe(comps, i)
        aux(shape, Obj.getField(o, name), Obj.getField(n, name), o, name)
      }
    | Value(_) => ()
    }
  switch shape {
  | Module(comps) =>
    for i in 0 to Array.length(comps) - 1 {
      let (shape, name) = Array.getUnsafe(comps, i)
      aux(shape, Obj.getField(o, name), Obj.getField(n, name), o, name)
    }
  | _ => assert(false)
  }
}
