module React = {
  type element = Jsx.element
  type component<'props> = Jsx.component<'props>
  external component: ('props => element) => component<'props> = "%component_identity"
  @val external null: element = "null"
  external int: int => element = "%identity"

  @module("react/jsx-runtime")
  external jsx: (component<'props>, 'props) => element = "jsx"
}

module List = {
  @react.component
  let make = (~renderItem: int => React.element=_ => React.null) => renderItem(1)
}

// The option is what the function returns, so `?renderItem` would not help
let renderItem = n => n > 1 ? Some(React.int(n)) : None
let x = <List renderItem />
