// The JSX module declares its own types instead of aliasing those of `Jsx`
module React = {
  @notUndefined type element
  type componentLike<'props, 'return> = 'props => 'return
  @notUndefined type component<-'props>
  external component: componentLike<'props, element> => component<'props> = "%component_identity"

  @module("react/jsx-runtime")
  external jsx: (component<'props>, 'props) => element = "jsx"

  type fragmentProps = {children?: element}
  @module("react/jsx-runtime") external jsxFragment: component<fragmentProps> = "Fragment"
}

@val external null: React.element = "null"

module List = {
  @react.component
  let make = (~separator: React.component<{"index": int}>) => {
    ignore(separator)
    null
  }
}

let x = <List separator={_ => null} />
