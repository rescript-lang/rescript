module React = {
  @notUndefined type element
  @val external null: element = "null"
  type componentLike<'props, 'return> = 'props => 'return
  @notUndefined type component<-'props>
  external component: componentLike<'props, element> => component<'props> = "%component_identity"

  @module("react/jsx-runtime")
  external jsx: (component<'props>, 'props) => element = "jsx"

  @module("react/jsx-runtime")
  external jsxs: (component<'props>, 'props) => element = "jsxs"

  external string: string => element = "%identity"
  external array: array<element> => element = "%identity"
}

module ReactDOM = {
  type domProps = {children?: React.element}
  external someElement: React.element => option<React.element> = "%identity"

  @module("react/jsx-runtime")
  external jsx: (string, domProps) => React.element = "jsx"
}

module Wrapper = {
  @react.component
  let make = (~value: 'value, ~children: React.element) => {
    <div>{children}</div>
  }
}

module SomeComponent = {
  @react.component
  let make = () => {
    <Wrapper>
      <button>{"yo"->React.string}</button>
      <div>{""->React.string}</div>
    </Wrapper>
  }
}
