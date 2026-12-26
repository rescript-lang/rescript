// A second JSX library, for `@@jsxConfig`
@notUndefined
type element

type press = Short | Long

external string: string => element = "%identity"

module Elements = {
  type props = {testDefault?: bool, children?: element}

  external someElement: element => option<element> = "%identity"
  @module("other") external jsx: (string, props) => element = "jsx"
}
