module Sync = {
  type props = {name: string}

  /** Doc comment for Sync */
  @react.componentWithProps
  let make = (props: props) => React.string(props.name)
  //  ^hov
}

let _ = <Sync name="a" />
//       ^hov

let _ = <Sync name="a" />
//       ^def

let _ = Sync.make
//           ^hov

let _ = Sync.make
//           ^def

let _ = Sync.make
//           ^ref

module DefinitionOfMake = {
  type props = {name: string}

  @react.componentWithProps
  let make = (props: props) => React.string(props.name)
  //  ^def
}

module ReferencesOfMake = {
  type props = {name: string}

  @react.componentWithProps
  let make = (props: props) => React.string(props.name)
  //  ^ref
}

let _ = <ReferencesOfMake name="a" />

module HoverProps = {
  type props = {name: string}

  @react.componentWithProps
  let make = (props: props) => React.string(props.name)
  //                                        ^hov
}

module Async = {
  type props = {name: string}

  @react.componentWithProps
  let make = async (props: props) => React.string(props.name)
  //  ^hov
}

let _ = <Async name="a" />
//       ^hov

let _ = <Async name="a" />
//       ^def

module Recursive = {
  type props = {depth: int}

  @react.componentWithProps
  let rec make = (props: props) =>
    props.depth <= 0
      ? React.null
      : React.createElement(React.component(make), {depth: props.depth - 1})
  //                                        ^def
}

let _ = <Recursive depth=1 />
//       ^ref

module RecursiveReferencesOfMake = {
  type props = {depth: int}

  @react.componentWithProps
  let rec make = (props: props) =>
    //    ^ref
    props.depth <= 0
      ? React.null
      : React.createElement(React.component(make), {depth: props.depth - 1})
}

let _ = <RecursiveReferencesOfMake depth=1 />

module Included = {
  include Sync
}

let _ = Included.make
//               ^def

module Annotated = {
  type props = {name: string}

  @react.componentWithProps
  let make: props => React.element = props => React.string(props.name)
  //  ^ref
}

let _ = <Annotated name="a" />

let _ = Annotated.make
//                ^ren renamed

module AnnotatedAsync = {
  type props = {name: string}

  @react.componentWithProps
  let make: props => promise<React.element> = async props => React.string(props.name)
  //  ^hov
}

let _ = <AnnotatedAsync name="a" />

module RecursiveShadowed = {
  type props = {depth: int}

  @react.componentWithProps
  let rec make = (props: props) =>
    //    ^ref
    props.depth <= 0
      ? React.null
      : React.createElement(React.component(make), {depth: props.depth - 1})
  //                                        ^ref

  let make = React.memo(make)
}
