// A `@@jsxConfig` applies to the items after it in its structure, so the hint
// names `React` here and not `Mini`
module React = {
  type element
  external string: string => element = "%identity"
  type component<'props>
  external component: ('props => element) => component<'props> = "%component_identity"
}

module Mini = {
  type element
  type component<'props>
  external component: ('props => element) => component<'props> = "%component_identity"
  external string: string => element = "%identity"
}

module Nested = {
  @@jsxConfig({version: 4, module_: "Mini"})

  @jsx.component
  let make = (~name) => Mini.string(name)
}

module Default = {
  @react.component
  let make = (~name: string) => name
}

@@jsxConfig({version: 4, module_: "Mini"})
