module React = {
  type element = Jsx.element
  type component<'props> = Jsx.component<'props>
  external component: ('props => element) => component<'props> = "%component_identity"
  @val external null: element = "null"

  @module("react/jsx-runtime")
  external jsx: (component<'props>, 'props) => element = "jsx"
}

module Card = {
  @react.component
  let make = (~icon=React.null) => icon
}

let f = async (icon: promise<option<React.element>>) => <Card icon={await /* loading */ icon} />
