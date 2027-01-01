open Mocha
open Test_utils

// Stand-ins for the parts of the DOM that ReactTestUtils uses
external asElement: 'a => ReactDOMTypes.element = "%identity"
let setDocument: 'a => unit = %raw(`value => { globalThis.document = value; }`)
let removeDocument: unit => unit = %raw(`() => { delete globalThis.document; }`)

describe(__MODULE__, () => {
  test("findBySelector returns None when nothing matches", () => {
    let element = asElement({"querySelector": _ => Nullable.null})
    eq(__LOC__, element->ReactTestUtils.DOM.findBySelector("a"), None)
  })

  test("findBySelector returns the element that matches", () => {
    let link = asElement({"textContent": "link"})
    let element = asElement({"querySelector": _ => Nullable.make(link)})
    eq(__LOC__, element->ReactTestUtils.DOM.findBySelector("a"), Some(link))
  })

  test("prepareContainer accepts a document without a body", () => {
    let container = ref(None)
    let element = asElement({"tagName": "DIV"})
    setDocument({"body": Nullable.null, "createElement": _ => element})
    try ReactTestUtils.prepareContainer(container, ()) catch {
    | exn =>
      removeDocument()
      throw(exn)
    }
    removeDocument()
    eq(__LOC__, container.contents, Some(element))
  })
})
