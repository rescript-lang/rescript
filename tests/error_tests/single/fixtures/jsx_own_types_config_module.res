// The hint names the module set for this file, capitalized as in the transform
@@jsxConfig({version: 4, module_: "mini"})

module Mini = {
  type element
  type component<'props>
  external component: ('props => element) => component<'props> = "%component_identity"
  external int: int => element = "%identity"
}

@jsx.component
let make = () => 1
