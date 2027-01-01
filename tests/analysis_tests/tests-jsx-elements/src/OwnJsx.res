@notUndefined
type element

@notUndefined
type component<-'props>

external component: ('props => element) => component<'props> = "%component_identity"
external string: string => element = "%identity"
