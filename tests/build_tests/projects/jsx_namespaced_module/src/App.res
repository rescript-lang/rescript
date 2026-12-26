module Greeting = {
  @jsx.component
  let make = (~name) => <p title="greeting">{MyLib.Jsx.string(name)}</p>
}

module AsyncGreeting = {
  @jsx.component
  let make = async (~name) => <Greeting name={await name} />
}

let app =
  <>
    <Greeting name="a" />
    <AsyncGreeting name={Promise.resolve("b")} />
  </>
