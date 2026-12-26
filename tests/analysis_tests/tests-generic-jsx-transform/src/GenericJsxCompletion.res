// <div
//      ^com

// <div testing={}
//               ^com

module SomeComponent = {
  @jsx.component
  let make = (~someProp) => {
    let someString = ""
    let someInt = 12
    let someArr = [GenericJsx.null]
    ignore(someInt)
    ignore(someArr)
    // someString->st
    //               ^com
    open GenericJsx
    <div>
      {GenericJsx.string(someProp ++ someString)}
      <div> {GenericJsx.null} </div>
      // {someString->st}
      //                ^com
    </div>
  }
}

// The props of custom components, whose type is the JSX module's `component`
// <SomeComponent s
//                 ^com

module ExternalComponent = {
  @module("some-library") @jsx.component
  external make: (~title: string, ~size: [#small | #large]=?) => GenericJsx.element = "Component"
}

// <ExternalComponent t
//                     ^com

// <ExternalComponent size={}
//                          ^com

module type Component = {
  @jsx.component
  let make: (~label: string) => GenericJsx.element
}

module WithInterface: Component = {
  @jsx.component
  let make = (~label) => GenericJsx.string(label)
}

// <WithInterface l
//                 ^com
