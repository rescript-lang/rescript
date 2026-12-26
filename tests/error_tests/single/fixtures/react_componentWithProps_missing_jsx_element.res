module React = {
  @notUndefined type element
  @notUndefined type component<-'props>
  external component: ('props => element) => component<'props> = "%component_identity"
}

type props<'a> = {value: 'a}

@react.componentWithProps
let make = (props: props<int>) => props.value
