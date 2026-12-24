type element
type component<'props>
type fragmentProps = {children?: element}
external component: ('props => element) => component<'props> = "%component_identity"
external string: string => element = "%identity"
external array: array<element> => element = "%identity"
@module("own-jsx") external jsx: (component<'props>, 'props) => element = "jsx"
@module("own-jsx") external jsxs: (component<'props>, 'props) => element = "jsxs"
@module("own-jsx") external jsxFragment: component<fragmentProps> = "Fragment"
