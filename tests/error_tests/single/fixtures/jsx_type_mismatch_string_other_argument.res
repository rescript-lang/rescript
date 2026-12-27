// The value `string` of the JSX module takes no string, so no hint tells to
// convert the string with it.
module MyJsx = {
  type element
  type component<'props>
  type componentLike<'props, 'return> = 'props => 'return
  external component: componentLike<'props, element> => component<'props> = "%component_identity"
  @module("x") external jsx: (component<'props>, 'props) => element = "jsx"
  @module("x") external jsxs: (component<'props>, 'props) => element = "jsxs"
  external string: int => element = "foo"
}

@@jsxConfig({version: 4, module_: "MyJsx"})

module C = {
  @jsx.component
  let make = (~name: string) => name
}
