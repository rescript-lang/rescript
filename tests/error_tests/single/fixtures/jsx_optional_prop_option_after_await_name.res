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
  @react.component
  let make = (~noawait=false, ~icon=React.null) => noawait ? React.null : icon
}

// The name of the prop before the value ends in `await`
let f = (noawait, icon: option<React.element>) => <Card noawait icon />
