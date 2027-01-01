module React = {
  @notUndefined type element
  external int: int => element = "%identity"
  @notUndefined type component<-'props>
  external component: ('props => element) => component<'props> = "%component_identity"
  external promise: promise<element> => element = "%identity"
}

@react.component
let make = async () => 1
