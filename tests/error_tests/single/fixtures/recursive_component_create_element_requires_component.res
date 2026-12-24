module React = {
  @notUndefined type element
  @val external null: element = "null"
  external string: string => element = "%identity"
  type componentLike<'props, 'return> = 'props => 'return
  @notUndefined type component<-'props>
  external component: componentLike<'props, element> => component<'props> = "%component_identity"

  @module("react")
  external createElement: (component<'props>, 'props) => element = "createElement"
}

@react.component
let rec make = (~foo) => React.createElement(make, {foo: foo})
