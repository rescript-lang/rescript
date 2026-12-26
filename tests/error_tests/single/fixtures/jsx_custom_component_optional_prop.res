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

  external float: float => element = "%identity"
}

module CustomComponent = {
  @react.component
  let make = (~someOpt=?) => {
    React.float(
      switch someOpt {
      | Some(5.) => 1.
      | _ => 2.
      },
    )
  }
}

let o = Some(1.)

let x = <CustomComponent someOpt=o />
