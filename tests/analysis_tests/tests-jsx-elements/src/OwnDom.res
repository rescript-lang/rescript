type size = Small | Large

// The props can be an alias of a record of the same file
type attributes = {
  testing?: bool,
  test2?: string,
  size?: size,
  children?: OwnJsx.element,
}

module HostElements = {
  // The bindings for React name this type `domProps`, others `props`
  type domProps = attributes

  external someElement: OwnJsx.element => option<OwnJsx.element> = "%identity"
  @module("own-dom") external jsx: (string, domProps) => OwnJsx.element = "jsx"
}
