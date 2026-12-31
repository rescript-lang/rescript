module React = {
  @notUndefined type element
  @notUndefined type component<-'props>
  external component: ('props => element) => component<'props> = "%component_identity"
  external string: string => element = "%identity"
  external promise: promise<element> => element = "%identity"
}

module Components: {
  type props = {name: string}
  let used: React.component<props>
} = {
  type props = {name: string}

  @react.componentWithProps
  let unused = (props: props) => React.string(props.name)

  @react.componentWithProps
  let unusedAsync = async (props: props) => React.string(props.name)

  @react.componentWithProps
  let unusedAnnotated: props => React.element = props => React.string(props.name)

  @react.componentWithProps
  let used = (props: props) => React.string(props.name)
}
