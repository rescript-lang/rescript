module React = {
  @notUndefined type element
  type componentLike<'props, 'return> = 'props => 'return
  @notUndefined type component<-'props>
  external component: componentLike<'props, element> => component<'props> = "%component_identity"
  external string: string => element = "%identity"
}

type props = {label: string}

module C = {
  @react.componentWithProps(: props)
  let make = (props: props) => React.string(props.label)
}

let c = C.make
