@@jsxConfig({version: 4})

// Components defined with componentWithProps are live when they are used, and
// so is what they use.

module Sync = {
  type props = {name: string}
  @react.componentWithProps
  let make = (props: props) => React.string(props.name)
}

module SyncInferred = {
  type props = {name: string}
  @react.componentWithProps
  let make = props => React.string(props.name)
}

module Async = {
  type props = {name: string}
  @react.componentWithProps
  let make = async (props: props) => React.string(props.name)
}

module Generic = {
  type props = {name: string}
  @jsx.componentWithProps
  let make = (props: props) => React.string(props.name)
}

let usedByUsesHelper = name => React.string(name)

module UsesHelper = {
  type props = {name: string}
  @react.componentWithProps
  let make = (props: props) => usedByUsesHelper(props.name)
}

module WithSignature: {
  type props = {name: string}
  let make: React.component<props>
} = {
  type props = {name: string}
  @react.componentWithProps
  let make = (props: props) => React.string(props.name)
}

Console.log([
  <Sync name="a" />,
  <SyncInferred name="b" />,
  <Async name="c" />,
  <Generic name="d" />,
  <UsesHelper name="e" />,
  <WithSignature name="f" />,
])

// Unused components, and what only they use, are dead.

module Unused = {
  type props = {name: string}
  @react.componentWithProps
  let make = (props: props) => React.string(props.name)
}

module UnusedAsync = {
  type props = {name: string}
  @react.componentWithProps
  let make = async (props: props) => React.string(props.name)
}

module UnusedRecursive = {
  type props = {depth: int}
  @react.componentWithProps
  let rec make = (props: props) =>
    props.depth <= 0
      ? React.null
      : React.createElement(React.component(make), {depth: props.depth - 1})
}

let usedByUnused = name => React.string(name)

module UnusedWithHelper = {
  type props = {name: string}
  @react.componentWithProps
  let make = (props: props) => usedByUnused(props.name)
}
