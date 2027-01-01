module Mini = {
  type element
  external string: string => element = "%identity"
  type component<'props>
  external component: ('props => element) => component<'props> = "%component_identity"
}

module Nested = {
  @@jsxConfig({version: 4, module_: "Mini"})

  @jsx.component
  let make = (~name: string) => name
}
