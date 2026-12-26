// The module of the host elements: the default of the JSX module, or `elements`
let default =
  <div title="a">
    <br />
    {React.null}
  </div>

module ReactWithElements = {
  @@jsxConfig({elements: "MyDom.Elements"})

  let one =
    <div key="k">
      <br />
    </div>

  // Other tags and fragments come from the JSX module
  let other =
    <>
      <Component />
    </>

  module SetsModule = {
    // Another JSX module has its own default
    @@jsxConfig({module_: "Preact"})

    let default =
      <div>
        <br />
      </div>

    @@jsxConfig({elements: "preactDom"})

    let configured =
      <div>
        <br />
      </div>
  }

  let restored = <br />
}

module Both = {
  @@jsxConfig({elements: "MyLibDom.Elements", module_: "MyLib.Jsx"})

  @jsx.component
  let make = (~children) => <p>{children}</p>
}

module Reset = {
  @@jsxConfig({elements: "MyDom"})
  @@jsxConfig({module_: "react"})
  let default = <br />
}

let restored = <br />
