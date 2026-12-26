module Greeting = {
  @jsx.component
  let make = (~name) => <p title="greeting">{MyLib.Jsx.string(name)}</p>
}

let app =
  <div>
    <Greeting name="a" />
    <Greeting name="b" />
  </div>
