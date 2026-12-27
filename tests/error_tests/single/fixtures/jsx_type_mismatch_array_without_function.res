// The JSX module declares none of the functions that the hints name, such as
// `string`, so a hint doesn't tell to call them.
module MyJsx = {
  type element
  type component<'props>
  type componentLike<'props, 'return> = 'props => 'return
  external component: componentLike<'props, element> => component<'props> = "%component_identity"
  @module("x") external jsx: (component<'props>, 'props) => element = "jsx"
  @module("x") external jsxs: (component<'props>, 'props) => element = "jsxs"
}

@@jsxConfig({version: 4, module_: "MyJsx"})

module C = {
  @jsx.component
  let make = (~names: array<string>) => names
}
