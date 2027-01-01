@@config({flags: ["-bs-jsx", "4"]})

open Mocha
open Test_utils

module Page = {
  @react.component
  let make = (~serverUrl=?) => {
    let url = RescriptReactRouter.useUrl(~serverUrl?, ())
    switch url.path {
    | list{"book", id} => React.string(id)
    | _ => React.null
    }
  }
}

describe(__MODULE__, () => {
  test("dangerouslyGetInitialUrl reads the server's url", () => {
    let {path, search} = RescriptReactRouter.dangerouslyGetInitialUrl(
      ~serverUrlString="/book/1/?edit=true",
      (),
    )
    eq(__LOC__, path, list{"book", "1"})
    eq(__LOC__, search, "edit=true")
  })

  test("a page renders the server's url", () => {
    let serverUrl = RescriptReactRouter.dangerouslyGetInitialUrl(~serverUrlString="/book/1", ())
    eq(__LOC__, ReactDOMServer.renderToString(<Page serverUrl />), "1")
  })
})
