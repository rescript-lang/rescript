// `React.array` takes a labelled argument, so no hint tells to pipe into it.
@@config({
  flags: ["-bs-jsx", "4"],
})

module React = {
  @notUndefined type element
  external array: (~items: array<element>) => element = "%identity"
  type componentLike<'props, 'return> = 'props => 'return
  @notUndefined type component<-'props>
  external component: componentLike<'props, element> => component<'props> = "%component_identity"

  @module("react/jsx-runtime")
  external jsx: (component<'props>, 'props) => element = "jsx"

  type fragmentProps = {children?: element}
  @module("react/jsx-runtime") external jsxFragment: component<fragmentProps> = "Fragment"

  external string: string => element = "%identity"
}

let items: array<React.element> = []

let x = <>{items}</>
