// Escaped contextual keywords print bare
let \"open" = dialog.\"open"
let {\"private", \"as"} = options
type t = {\"mutable": bool, mutable \"when": int}
let f = (~\"as", ~\"open"=false) => <Dialog \"as" \"open" />
type \"rec" = int

// A statement that is only `open`, `exception` or `external` is printed
// escaped; parentheses keep the other names from reading as keywords
let f = () => {
  ignore()
  (open)
  Belt.x
  (exception)
  Foo
  (open)
  !x
}
(external)
r.x = 1
type u = Foo
\"open"
Belt.x
let (rec as x) = 1
let f = x =>
  switch x {
  | exception (as) => 1
  | exception (when) => 2
  | exception (of) => 3
  | exception exception => 4
  }
type t = (private)
type t = (private as 'a)
type t = (private<int>)
module X: S with type t = (private) = M
type t = (private as 'a) = {x: int}
type t = (private) = A | B
type t = (private<int>) = {x: int}

// Unparenthesized where nothing else is possible
let rec = 1
let rec: int = 1
let f = () => open
type t = private => int

// A name on the next line would make `type rec` recursive
type \"rec"
foo

// A first statement that is a name, followed by a lowercase name, is
// parenthesized: the braces would read as a record
let first = () => {open; foo()}
let firstName = () => {x; foo()}
let firstPath = () => {M.x; y}
let firstBeforeModule = () => {x; Console.log(1)}
let firstBeforeFunction = () => {x; open => open}
let firstBeforeAsync = () => {x; async y => y}
let firstBeforeTemplate = () => {open; tag`text`}

// An attribute goes before the escaped name: in parentheses it would be the
// payload of the exception declared just before
let attributedAfterException = () => {
  exception E
  @warning("-26") \"open"
  E
}

// The type annotation stays outside the parentheses
let (rec as recAlias): type a. a => a = x => x
let (rec as recPoly): 'a. 'a => 'a = x => x

// A doc comment after `exception` starts its pattern
let exceptionDoc = switch f() {
| exception /** Recover */ Oops => 0
| exception (/** Recover */ Oops) => 0
| x => x
}

// An attribute stays on the annotated pattern
let @warning("-26") (rec as recAttributed: int) = 1
let (@a rec as recAliasAttributed): int = 1

// With type arguments `private` is a name and needs no parentheses
type privateWithArgs = /* before */ private<success, err>

// Only braces that could be a record need `(x)`: not those of a switch case,
// `if`, `while`, `for` or `finally`, nor a next statement starting with an
// operator. These parentheses are dropped.
let noParensInCase = switch c {
| A =>
  (x)
  y
| B => z
}
let noParensInIf = if c {
  (x)
  y
} else {
  (x)
  tag`a`
}
let noParensInLoops = () => {
  while c {
    (x)
    y
  }
  for i in 0 to 1 {
    (x)
    y
  }
}
let noParensInFinally = try f() catch {
| _ => ()
} finally {
  (x)
  y
}
let noParensBeforeUnary = () => {
  (x)
  !y
}

// A comment before the pattern stays before the parentheses
let /* c */ (rec as recInner) as recOuter = ()
