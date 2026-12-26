module React = {
  @notUndefined type element
  @notUndefined type component<-'props>
  external component: ('props => element) => component<'props> = "%component_identity"
  external forwardRef: (('props, 'ref) => element) => component<'props> = "%identity"
}

@react.component
let make = React.forwardRef((_, _ref) => 1)
