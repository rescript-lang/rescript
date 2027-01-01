module React = {
  @notUndefined type element
  @val external null: element = "null"
  type componentLike<'props, 'return> = 'props => 'return
  @notUndefined type component<-'props>

  external component: componentLike<'props, element> => component<'props> = "%component_identity"

  @module("react/jsx-runtime")
  external jsx: (component<'props>, 'props) => element = "jsx"
}

module List = {
  type separatorProps = {index: int}

  @react.component
  let make = (~itemSeparatorComponent: React.component<separatorProps>) => React.null
}

let _ = <List itemSeparatorComponent={_props => React.null} />
