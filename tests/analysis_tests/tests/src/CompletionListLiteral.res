type kind = First | Second

let takesList = (xs: list<kind>) => ignore(xs)
let takesNested = (xs: list<list<kind>>) => ignore(xs)

// let ys: list<kind> = list{First, }
//                                 ^com

// let ys: list<kind> = list{First, Se}
//                                    ^com

// let ys: list<kind> = list{}
//                           ^com

// let ys: list<kind> = list{Fi, Second}
//                             ^com

// let _ = takesList(list{})
//                        ^com

// let _ = takesList(list{First, Se, Second})
//                                ^com

// let _ = takesNested(list{list{First}, list{Se}})
//                                              ^com

// let ys: list<kind> =
//                     ^com

// let ys: array<list<kind>> = [list{Fi}]
//                                     ^com

// After the closing brace, there is nothing to complete.
// let ys: list<kind> = list{First}
//                                 ^com

// let ys: list<kind> = list{}
//                            ^com

let someKinds = list{First}
let someOptions = list{Some(First)}

// switch someKinds { | list{Se} => () | _ => () }
//                             ^com

// switch someKinds { | list{First, Se} => () | _ => () }
//                                    ^com

// switch someKinds { | list{First, } => () | _ => () }
//                                 ^com

// switch someKinds { | list{} => () | _ => () }
//                           ^com

// switch someKinds { | list{First} => () | _ => () }
//                                 ^com

// switch someKinds { | list{Fi, ...rest} => () | _ => () }
//                             ^com

// switch someOptions { | list{Some(Se)} => () | _ => () }
//                                    ^com

type item = {name: string}
let someItems = list{{name: "a"}}

// switch someItems { | list{first, ...rest} => first. | _ => "" }
//                                                    ^com

// switch someItems { | list{first, ...rest} => rest->tak | _ => list{} }
//                                                       ^com

// switch list{list{First}} { | list{list{Se}} => () | _ => () }
//                                          ^com

let someArrays = list{[First]}

// Inside an element, there is no new element of the list.
// switch someArrays { | list{[First, ]} => () | _ => () }
//                                   ^com

// let ys: list<kind> = list{dict{"a": 1, }}
//                                       ^com

// The type of the parameter is not known here.
// let f = (list{Se}: list<kind>) => ()
//                 ^com

// A comment before a new element.
// let ys: list<kind> = list{/* first */ }
//                                       ^com

// let ys: list<kind> = list{First, /* second */ }
//                                               ^com
