// An escaped contextual keyword is always a name, also where the keyword
// would go.
\"open"
Belt.x
let f = () => {
  ignore()
  \"exception"
  Foo
}
\"external"
foo()
let f = x =>
  switch x {
  | \"exception" => 1
  | exception \"as" => 2
  | exception \"when" => 3
  }
let \"rec" = 1
type \"rec" = int
type t = \"private"
// Positions count UTF-16 code units, so a character of more than one byte
// before the name must not hide its escape.
/* é 😀 */ let \"rec" as x = 1
