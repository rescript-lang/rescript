@genType
type variant =
  | @as("Illegal\"Name") IllegalName
  | @as("café\npath\\name") Utf8

@genType
type \"UppercaseVariant" = | @as("Illegal\"Name") IllegalName

@genType
type polymorphicVariant = [#"Illegal\"Name" | #"line\nbreak" | #"\u0041"]

@genType
type polymorphicVariantWithPayload = [#"line\nbreak"(int) | #"\"q\""(string) | #"back\\slash"]

@genType
let polymorphicVariant = (x: [#"line\nbreak" | #"\u0041"]) => x

@genType
let polymorphicVariantWithPayload = (x: [#"line\nbreak"(int) | #"\"q\""]) => x

@genType
type numericVariantWithPayload = [#1 | #"\u0032" | #3(int) | #"04"(string)]

@genType
let numericVariantWithPayload = (x: [#1 | #"\u0032" | #3(int) | #"04"(string)]) => x

@genType
type object_ = {"normalField": int, "escape\"me": int, "line\nbreak": int, "\u0041": int}

@genType
let object_ = {"escape\"me": 1, "line\nbreak": 2, "\u0041": 3}

@genType
type record = {
  normalField: variant,
  @as("Renamed'Field") renamedField: int,
  \"Illegal-field name": int,
  \"UPPERCASE": int,
}

@genType
let myRecord = {
  normalField: IllegalName,
  renamedField: 42,
  \"Illegal-field name": 7,
  \"UPPERCASE": 100,
}

/* https://github.com/rescript-lang/rescript/issues/8312 */
type props = {}
let make = (_: props) => React.null

@genType
let \"Icon_Add": props => React.element = make

@genType
let \"SomeValue" = "hello"
