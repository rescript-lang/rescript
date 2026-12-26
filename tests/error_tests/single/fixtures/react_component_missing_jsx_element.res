module React = {
  @notUndefined type element
  @notUndefined type component<-'props>
  external component: ('props => element) => component<'props> = "%component_identity"
}

@react.component
let make = () => 1
