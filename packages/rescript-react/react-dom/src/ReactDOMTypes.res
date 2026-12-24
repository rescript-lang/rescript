/***
The DOM classes that React DOM's API refers to.

They are declared here so that this package doesn't depend on a DOM binding. Each type states its class and all its superclasses, so `:>` converts it to and from the types of any DOM binding that declares the same classes and superclasses with `@instanceOf`, at no runtime cost:

```
// `element` as another package declares it
module DOM = {
  @instanceOf("EventTarget") type eventTarget
  @instanceOf("Node") type node = private eventTarget
  @instanceOf("Element") type element = private node
  @send external scrollIntoView: element => unit = "scrollIntoView"
}

let handleClick = event => (event->ReactEvent.Mouse.currentTarget :> DOM.element)->DOM.scrollIntoView
```

A coercion only goes to the same class or to a superclass. To narrow a value to a subclass, match on an untagged variant, which checks it with `instanceof`:

```
@instanceOf("HTMLInputElement") type input = private ReactDOMTypes.element
@get external value: input => string = "value"

@unboxed type target = Input(input) | Other(ReactDOMTypes.eventTarget)

let getValue = event =>
  switch Other(event->ReactEvent.Form.target) {
  | Input(input) => Some(input->value)
  | Other(_) => None
  }
```
*/

@instanceOf("EventTarget") type eventTarget
@instanceOf("Window") type window = private eventTarget
@instanceOf("AbortSignal") type abortSignal = private eventTarget

@instanceOf("Node") type node = private eventTarget
@instanceOf("Document") type document = private node
@instanceOf("Element") type element = private node

@instanceOf("Event") type event
@instanceOf("AnimationEvent") type animationEvent = private event
@instanceOf("ClipboardEvent") type clipboardEvent = private event
@instanceOf("ToggleEvent") type toggleEvent = private event
@instanceOf("TransitionEvent") type transitionEvent = private event
@instanceOf("UIEvent") type uiEvent = private event
@instanceOf("CompositionEvent") type compositionEvent = private uiEvent
@instanceOf("FocusEvent") type focusEvent = private uiEvent
@instanceOf("KeyboardEvent") type keyboardEvent = private uiEvent
@instanceOf("TouchEvent") type touchEvent = private uiEvent
@instanceOf("MouseEvent") type mouseEvent = private uiEvent
@instanceOf("PointerEvent") type pointerEvent = private mouseEvent
@instanceOf("WheelEvent") type wheelEvent = private mouseEvent

@instanceOf("DataTransfer") type dataTransfer
@instanceOf("TouchList") type touchList

@instanceOf("Blob") type blob
@instanceOf("File") type file = private blob
@instanceOf("FormData") type formData
@instanceOf("ReadableStream") type readableStream
