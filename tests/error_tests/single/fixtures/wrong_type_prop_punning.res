module React = {
  @notUndefined type element
  @val external null: element = "null"
  type componentLike<'props, 'return> = 'props => 'return
  @notUndefined type component<-'props>
  external component: componentLike<'props, element> => component<'props> = "%component_identity"

  @module("react/jsx-runtime")
  external jsx: (component<'props>, 'props) => element = "jsx"
}

module Level2 = {
  @react.component
  let make = (~someProp: float) => {
    React.null
  }
}

module Level1 = {
  @react.component
  let make = (~someProp: array<int>) => {
    <Level2 someProp />
  }
}
