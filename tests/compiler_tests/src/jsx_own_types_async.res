@@config({
  flags: ["-bs-jsx", "4"],
})

@@jsxConfig({version: 4, module_: "OwnJsx"})

// A JSX module that declares its own types and doesn't use the runtime's `Jsx`.
// Async components go through its `promise`.
module OwnJsx = {
  @notUndefined type element
  type componentLike<'props, 'return> = 'props => 'return
  @notUndefined type component<-'props>

  external component: componentLike<'props, element> => component<'props> = "%component_identity"

  @module("own-runtime")
  external jsx: (component<'props>, 'props) => element = "jsx"

  external string: string => element = "%identity"

  @module("own-runtime")
  external promise: promise<element> => element = "suspend"
}

module Labelled = {
  @jsx.component
  let make = async (~name) => OwnJsx.string(name)
}

module WithProps = {
  type props = {name: string}

  @jsx.componentWithProps
  let make = async (props: props) => OwnJsx.string(props.name)
}

let labelled = <Labelled name="a" />
let withProps = <WithProps name="b" />
