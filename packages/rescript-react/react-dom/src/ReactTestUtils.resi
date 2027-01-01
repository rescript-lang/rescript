let act: (unit => unit) => unit

let actAsync: (unit => promise<'a>) => promise<unit>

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

module Simulate: {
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

  let changeWithValue: (ReactDOMTypes.element, string) => unit
  let changeWithChecked: (ReactDOMTypes.element, bool) => unit

  @module("react-dom/test-utils") @scope("Simulate")
  external canPlay: ReactDOMTypes.element => unit = "canPlay"

  @module("react-dom/test-utils") @scope("Simulate")
  external timeUpdate: ReactDOMTypes.element => unit = "timeUpdate"

  @module("react-dom/test-utils") @scope("Simulate")
  external ended: ReactDOMTypes.element => unit = "ended"

  @module("react-dom/test-utils") @scope("Simulate")
  external focus: ReactDOMTypes.element => unit = "focus"
}

module DOM: {
  @return(nullable) @get
  external value: ReactDOMTypes.element => option<string> = "value"

  let findBySelector: (ReactDOMTypes.element, string) => option<ReactDOMTypes.element>
  let findByAllSelector: (ReactDOMTypes.element, string) => array<ReactDOMTypes.element>

  let findBySelectorAndTextContent: (
    ReactDOMTypes.element,
    string,
    string,
  ) => option<ReactDOMTypes.element>

  let findBySelectorAndPartialTextContent: (
    ReactDOMTypes.element,
    string,
    string,
  ) => option<ReactDOMTypes.element>
}

let prepareContainer: (ref<option<ReactDOMTypes.element>>, unit) => unit
let cleanupContainer: (ref<option<ReactDOMTypes.element>>, unit) => unit
let getContainer: ref<option<ReactDOMTypes.element>> => ReactDOMTypes.element
