// `open`, `exception` and `external` followed on the same line by an
// identifier, a string or a number are misspelled declarations: a variable is
// never followed by one of these.
open belt
exception foo
external "f": int = "f"
let f = () => {
  open belt
  1
}
let x = 1

// So are a capitalised name after `external`, and an attribute after any of
// the three words or after `type rec`: it goes before the declaration
external F: int = "f"
external @attr f: int = "f"
open @attr Belt
exception @attr E
type rec @attr t = int

// Escaped, `of` is a name, not the keyword of `module type of`
module type X = module type \"of" Foo
