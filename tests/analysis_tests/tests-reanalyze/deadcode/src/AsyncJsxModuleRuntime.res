type element
type component<'props>

external component: ('props => element) => component<'props> = "%component_identity"
external string: string => element = "%identity"

@module("own-runtime")
external jsx: (component<'props>, 'props) => element = "jsx"

@module("own-runtime")
external suspend: promise<element> => element = "suspend"

let promise = p => suspend(p)
