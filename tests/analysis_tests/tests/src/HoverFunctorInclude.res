// An include of an application to two arguments in another file
module I = {
  include HoverFunctorApply.Both
}

let make = I.make
//           ^def

let pair: I.t = (1, "a")
//    ^hov

// An alias of that application, from this file
let aliasMake = HoverFunctorApply.BothAlias.make
//                                          ^def

let aliasModule = HoverFunctorApply.BothAlias.make
//                                   ^def

module A = HoverFunctorApply.BothAlias
//     ^hov
