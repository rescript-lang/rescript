@@config({flags: ["-bs-test-ast-conversion"]})

module React = {
  @notUndefined type element
  @val external null: element = "null"
  type componentLike<'props, 'return> = 'props => 'return
  @notUndefined type component<-'props>
  external component: componentLike<'props, element> => component<'props> = "%component_identity"

  @module("react/jsx-runtime")
  external jsx: (component<'props>, 'props) => element = "jsx"
}

module Component = {
  @react.component
  let make = (~foo: string) => React.null
}

let _ = <Component bar="hello" />
