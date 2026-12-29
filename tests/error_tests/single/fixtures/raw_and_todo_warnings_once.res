// The type checker types a field of a polymorphic type again if the first
// attempt fails
type t = {f: 'a. 'a => int}

let raw = {f: %raw("foo +")}

let todo = {f: %todo("later")}
