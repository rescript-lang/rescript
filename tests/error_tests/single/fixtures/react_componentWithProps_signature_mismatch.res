@@jsxConfig({version: 4, module_: "Jsx"})

module Greeting: {
  type props = {name: string}
  let make: string
} = {
  type props = {name: string}

  @react.componentWithProps
  let make = (_props: props) => Jsx.null
}
