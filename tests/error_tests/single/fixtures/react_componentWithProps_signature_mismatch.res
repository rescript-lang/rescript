module React = {
  @notUndefined type element
  @notUndefined type component<-'props>
  external component: ('props => element) => component<'props> = "%component_identity"
  @val external null: element = "null"
}

module Greeting: {
  type props = {name: string}
  let make: string
} = {
  type props = {name: string}

  @react.componentWithProps
  let make = (_props: props) => React.null
}
