module React = {
  @notUndefined type element
  @notUndefined type component<-'props>
  external component: ('props => element) => component<'props> = "%component_identity"
  external promise: promise<element> => element = "%identity"
}

@react.component
let make = async () => 1
