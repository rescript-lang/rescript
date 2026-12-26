@@jsxConfig({version: 4, module_: "Mini"})

module Mini = {
  type element
  type component<'props>
  external component: ('props => element) => component<'props> = "%component_identity"
  external string: string => element = "%identity"
  external promise: promise<string> => element = "%identity"
}

@jsx.component
let make = async (~name) => Mini.string(name)
