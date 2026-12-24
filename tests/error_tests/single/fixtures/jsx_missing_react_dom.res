module React = {
  @notUndefined type element
  external string: string => element = "%identity"
}

// @rescript/react-dom, which has ReactDOM, is not a dependency
let x = <div title="a"> {React.string("b")} </div>
