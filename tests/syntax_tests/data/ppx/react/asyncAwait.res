let f = a => Promise.resolve(a + a)

module C0 = {
  @react.component
  let make = async (~a) => {
    let a = await f(a)
    <div> {React.int(a)} </div>
  }
}

module C1 = {
  @react.component
  let make = async (~status) => {
    switch status {
    | #on => React.string("on")
    | #off => React.string("off")
    }
  }
}

module Braced = {
  @react.component
  let make = {async (~a) => {
    let a = await f(a)
    <div> {React.int(a)} </div>
  }}
}

module GenericModule = {
  @@jsxConfig({version: 4, module_: "Preact"})

  module Labelled = {
    @jsx.component
    let make = async (~a) => Preact.int(await f(a))
  }

  module WithProps = {
    type props = {a: int}

    @jsx.componentWithProps
    let make = async (props: props) => Preact.int(await f(props.a))
  }
}
