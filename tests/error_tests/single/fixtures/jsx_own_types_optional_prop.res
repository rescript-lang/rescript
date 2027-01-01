module React = {
  @notUndefined type element
  @notUndefined type component<-'props>
  external component: ('props => element) => component<'props> = "%component_identity"
  @val external null: element = "null"

  @module("react/jsx-runtime")
  external jsx: (component<'props>, 'props) => element = "jsx"
}

module Card = {
  @react.component
  let make = (~icon=React.null) => icon
}

// The value is an element already, so the hint is about the optional prop
let f = (icon: option<React.element>) => <Card icon />
