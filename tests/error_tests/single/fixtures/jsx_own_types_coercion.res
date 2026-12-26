module React = {
  @notUndefined type element
  @notUndefined type component<-'props>
  external component: ('props => element) => component<'props> = "%component_identity"
  @val external null: element = "null"

  @module("react/jsx-runtime")
  external jsx: (component<'props>, 'props) => element = "jsx"
}

// A private element type, such as one that only a function can create
module Html = {
  type t = private React.element
  @module("html") external parse: string => t = "parse"
}

@react.component
let make = (~title) => Html.parse(title)
