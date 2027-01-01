let other = dict{"b": 2}

let d = dict{"a": 1, ...other}
//      ^ast

// The keys are printed as they are spelled in the source
let dict{"a\nb": ?x, "c": ?_} = other
//  ^ast
