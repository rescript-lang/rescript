@@config({
  flags: ["-bs-jsx", "4"],
})

module React = {
  @notUndefined type element
  external float: float => element = "%identity"
  type componentLike<'props, 'return> = 'props => 'return
  @notUndefined type component<-'props>
  external component: componentLike<'props, element> => component<'props> = "%component_identity"

  @module("react/jsx-runtime")
  external jsx: (component<'props>, 'props) => element = "jsx"

  type fragmentProps = {children?: element}
  @module("react/jsx-runtime") external jsxFragment: component<fragmentProps> = "Fragment"
}

module CustomComponent = {
  @react.component
  let make = (~children) => {
    <>{children}</>
  }
}

let x = <CustomComponent>{1.}</CustomComponent>
