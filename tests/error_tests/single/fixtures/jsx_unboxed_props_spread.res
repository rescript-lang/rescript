module React = {
  @notUndefined type element
  @notUndefined type component<-'props>

  external component: ('props => element) => component<'props> = "%component_identity"

  external string: string => element = "%identity"

  @module("react/jsx-runtime")
  external jsx: (component<'props>, 'props) => element = "jsx"
}

@unboxed type props = {title: string}

module Title = {
  @react.componentWithProps
  let make = (props: props) => React.string(props.title)
}

let props = {title: "x"}
let el = <Title {...props} />
