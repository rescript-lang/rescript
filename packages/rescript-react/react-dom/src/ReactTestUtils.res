type undefined = nullable<unit>

let undefined: undefined = Nullable.undefined

@module("react-dom/test-utils")
external reactAct: (unit => undefined) => unit = "act"

let act: (unit => unit) => unit = func => {
  let reactFunc = () => {
    func()
    undefined
  }
  reactAct(reactFunc)
}

@module("react-dom/test-utils")
external reactActAsync: (unit => promise<'a>) => promise<unit> = "act"

let actAsync = func => {
  let reactFunc = () => func()
  reactActAsync(reactFunc)
}

@module("react-dom/test-utils")
external isElement: 'element => bool = "isElement"

@module("react-dom/test-utils")
external isElementOfType: ('element, React.component<'props>) => bool = "isElementOfType"

@module("react-dom/test-utils")
external isDOMComponent: 'element => bool = "isDOMComponent"

@module("react-dom/test-utils")
external isCompositeComponent: 'element => bool = "isCompositeComponent"

@module("react-dom/test-utils")
external isCompositeComponentWithType: ('element, React.component<'props>) => bool =
  "isCompositeComponentWithType"

module Simulate = {
  @module("react-dom/test-utils") @scope("Simulate")
  external click: ReactDOMTypes.element => unit = "click"

  @module("react-dom/test-utils") @scope("Simulate")
  external clickWithEvent: (ReactDOMTypes.element, 'event) => unit = "click"

  @module("react-dom/test-utils") @scope("Simulate")
  external change: ReactDOMTypes.element => unit = "change"

  @module("react-dom/test-utils") @scope("Simulate")
  external blur: ReactDOMTypes.element => unit = "blur"

  @module("react-dom/test-utils") @scope("Simulate")
  external changeWithEvent: (ReactDOMTypes.element, 'event) => unit = "change"

  let changeWithValue = (element, value) => {
    let event = {
      "target": {
        "value": value,
      },
    }
    changeWithEvent(element, event)
  }

  let changeWithChecked = (element, value) => {
    let event = {
      "target": {
        "checked": value,
      },
    }
    changeWithEvent(element, event)
  }

  @module("react-dom/test-utils") @scope("Simulate")
  external canPlay: ReactDOMTypes.element => unit = "canPlay"

  @module("react-dom/test-utils") @scope("Simulate")
  external timeUpdate: ReactDOMTypes.element => unit = "timeUpdate"

  @module("react-dom/test-utils") @scope("Simulate")
  external ended: ReactDOMTypes.element => unit = "ended"

  @module("react-dom/test-utils") @scope("Simulate")
  external focus: ReactDOMTypes.element => unit = "focus"
}

@val external document: ReactDOMTypes.document = "document"

@send @return(nullable)
external querySelector: (ReactDOMTypes.element, string) => option<ReactDOMTypes.element> =
  "querySelector"

@send
external querySelectorAll: (
  ReactDOMTypes.element,
  string,
) => Array.arrayLike<ReactDOMTypes.element> = "querySelectorAll"

@get external textContent: ReactDOMTypes.element => string = "textContent"

@get @return(nullable)
external body: ReactDOMTypes.document => option<ReactDOMTypes.element> = "body"

@send
external createElement: (ReactDOMTypes.document, string) => ReactDOMTypes.element = "createElement"

@send external remove: ReactDOMTypes.element => unit = "remove"

@send
external appendChild: (ReactDOMTypes.element, ReactDOMTypes.element) => ReactDOMTypes.element =
  "appendChild"

let querySelectorAll = (element, string) => Array.fromArrayLike(querySelectorAll(element, string))

module DOM = {
  @return(nullable) @get
  external value: ReactDOMTypes.element => option<string> = "value"

  let findBySelector = (element, selector) => querySelector(element, selector)

  let findByAllSelector = (element, selector) => querySelectorAll(element, selector)

  let findBySelectorAndTextContent = (element, selector, content) =>
    querySelectorAll(element, selector)->Array.find(node => node->textContent === content)

  let findBySelectorAndPartialTextContent = (element, selector, content) =>
    querySelectorAll(element, selector)->Array.find(node =>
      node->textContent->String.includes(content)
    )
}

let prepareContainer = (container: ref<option<ReactDOMTypes.element>>, ()) => {
  let containerElement = document->createElement("div")
  switch document->body {
  | Some(body) => body->appendChild(containerElement)->ignore
  | None => ()
  }
  container := Some(containerElement)
}

let cleanupContainer = (container: ref<option<ReactDOMTypes.element>>, ()) => {
  switch container.contents {
  | Some(contents) => remove(contents)
  | None => ()
  }
  container := None
}

let getContainer = container =>
  switch container.contents {
  | Some(contents) => contents
  | None => throw(Not_found)
  }
