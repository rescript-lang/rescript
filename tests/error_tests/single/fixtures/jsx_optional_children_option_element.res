module JsxTypes = {
  type element
  type component<'props>
}

module React = {
  type element = JsxTypes.element
  type component<'props> = JsxTypes.component<'props>
  external component: ('props => element) => component<'props> = "%component_identity"
  @val external null: element = "null"

  @module("react/jsx-runtime")
  external jsx: (component<'props>, 'props) => element = "jsx"
}

module Card = {
  type props = {children?: React.element}

  @react.componentWithProps
  let make = (props: props) => props.children->Option.getOr(React.null)
}

// Children between tags can't be written with `?`
let f = (child: option<React.element>) => <Card>{child->Option.map(x => x)}</Card>
