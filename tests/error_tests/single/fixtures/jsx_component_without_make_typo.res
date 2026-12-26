@@config({
  flags: ["-bs-jsx", "4"],
})

module React = {
  @notUndefined type element
  type componentLike<'props, 'return> = 'props => 'return
  @notUndefined type component<-'props>
  external component: componentLike<'props, element> => component<'props> = "%component_identity"

  @module("react/jsx-runtime")
  external jsx: (component<'props>, 'props) => element = "jsx"

  type fragmentProps = {children?: element}
  @module("react/jsx-runtime") external jsxFragment: component<fragmentProps> = "Fragment"

  external string: string => element = "%identity"
}

module Button = {
  @react.component
  let mak = (~label) => React.string(label)
}

let x = <Button label="a" />
