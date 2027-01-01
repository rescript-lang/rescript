@notUndefined type element
@notUndefined type component<-'props>

@module("solid-js/jsx-runtime")
external jsx: (component<'props>, 'props) => element = "jsx"

@module("solid-js/jsx-runtime")
external jsxs: (component<'props>, 'props) => element = "jsxs"

external int: int => element = "%identity"
type domProps = {children?: element}

module Elements = {
  external someElement: element => option<element> = "%identity"

  @module("solid-js/jsx-runtime")
  external jsx: (string, domProps) => element = "jsx"

  @module("solid-js/jsx-runtime")
  external jsxs: (string, domProps) => element = "jsxs"
}

external array: array<element> => element = "%identity"
