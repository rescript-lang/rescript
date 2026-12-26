/* This is the whole synthetic event system of ReactJS/ReasonReact. The first module `Synthetic` represents
   the generic synthetic event. The rest are the specific ones.

   The `ReactSyntheticEvent` module from @rescript/react binds the members that React DOM and React Native
   share. Its functions accept the events of this module too, so code that doesn't depend on React DOM can use
   it for the events of every renderer. The functions of this module only accept React DOM's.

   Targets, native events and other DOM values have the types of `ReactDOMTypes`. Use `:>` to convert them to
   the types of a DOM binding.

   In each module, the type `t` commonly means "the type of that module" (OCaml convention). In our case, e.g.
   `ReactEvent.Mouse.t` represents a ReactJS synthetic mouse event. You'd use it to type your props:

   ```
   type props = {
     onClick: ReactEvent.Mouse.t => unit
   };
   ```

   All the methods and properties of a type of event are in the module, as seen below.

   Each module also has a `tag` type. You can ignore it; they're only needed by their `t` type. This way, we
   get to allow a base `Synthetic` event module with generic methods. So e.g. even a mouse event (`Mouse.t`)
   get to be passed to a generic handler:

   ```
   let handleClick = ({state, props}, event) => {
     ReactEvent.Mouse.preventDefault(event);
     ...
   };
   let handleSubmit = ({state, props}, event) => {
     // this handler can be triggered by either a Keyboard or a Mouse event;
     // conveniently use the generic preventDefault
     ReactEvent.Synthetic.preventDefault(event);
     ...
   };

   let render = (_) => <Foo onSubmit=handleSubmit onEnter=handleSubmit .../>;
   ```

   How to translate idioms from ReactJS:

   1. myMouseEvent.preventDefault() -> ReactEvent.Mouse.preventDefault(myMouseEvent)
   2. myKeyboardEvent.which -> ReactEvent.Keyboard.which(myKeyboardEvent)
 */
/** Marks an event as one of React DOM's. Functions of `ReactSyntheticEvent` accept such events, but the functions
 below don't accept the events of other renderers, whose `currentTarget`, for example, isn't a DOM element. */
type dom<'kind>

/* This names `event` rather than its alias `ReactSyntheticEvent.synthetic`: with one more alias, editor completion
 on some events never returns (a bug in how the compiler's editor analysis resolves aliases). */
type synthetic<'kind> = ReactSyntheticEvent.event<dom<'kind>>

module Synthetic: {
  type tag
  type t = synthetic<tag>
  @get external bubbles: synthetic<'a> => bool = "bubbles"
  @get external cancelable: synthetic<'a> => bool = "cancelable"

  @get
  external currentTarget: synthetic<'a> => ReactDOMTypes.element = "currentTarget"

  @get
  external defaultPrevented: synthetic<'a> => bool = "defaultPrevented"

  @get external eventPhase: synthetic<'a> => int = "eventPhase"
  @get external isTrusted: synthetic<'a> => bool = "isTrusted"

  @get
  external nativeEvent: synthetic<'a> => ReactDOMTypes.event = "nativeEvent"

  @send
  external preventDefault: synthetic<'a> => unit = "preventDefault"

  @send
  external isDefaultPrevented: synthetic<'a> => bool = "isDefaultPrevented"

  @send
  external stopPropagation: synthetic<'a> => unit = "stopPropagation"

  @send
  external isPropagationStopped: synthetic<'a> => bool = "isPropagationStopped"

  @get external target: synthetic<'a> => ReactDOMTypes.eventTarget = "target"
  @get external timeStamp: synthetic<'a> => float = "timeStamp"
  @get external type_: synthetic<'a> => string = "type"
  @send external persist: synthetic<'a> => unit = "persist"
}

/* Casts any event of React DOM to the general `Synthetic.t`. This is safe, since `Synthetic.t` is more general.
 To get a `ReactSyntheticEvent.t`, use `ReactSyntheticEvent.toSyntheticEvent`. */
external toSyntheticEvent: synthetic<'a> => Synthetic.t = "%identity"

module Clipboard: {
  type tag
  type t = synthetic<tag>
  @get external bubbles: t => bool = "bubbles"
  @get external cancelable: t => bool = "cancelable"
  @get external currentTarget: t => ReactDOMTypes.element = "currentTarget"
  @get external defaultPrevented: t => bool = "defaultPrevented"
  @get external eventPhase: t => int = "eventPhase"
  @get external isTrusted: t => bool = "isTrusted"
  @get external nativeEvent: t => ReactDOMTypes.clipboardEvent = "nativeEvent"
  @send external preventDefault: t => unit = "preventDefault"
  @send external isDefaultPrevented: t => bool = "isDefaultPrevented"
  @send external stopPropagation: t => unit = "stopPropagation"
  @send external isPropagationStopped: t => bool = "isPropagationStopped"
  @get external target: t => ReactDOMTypes.eventTarget = "target"
  @get external timeStamp: t => float = "timeStamp"
  @get external type_: t => string = "type"
  @send external persist: t => unit = "persist"
  @get external clipboardData: t => ReactDOMTypes.dataTransfer = "clipboardData"
}

module Composition: {
  type tag
  type t = synthetic<tag>
  @get external bubbles: t => bool = "bubbles"
  @get external cancelable: t => bool = "cancelable"
  @get external currentTarget: t => ReactDOMTypes.element = "currentTarget"
  @get external defaultPrevented: t => bool = "defaultPrevented"
  @get external eventPhase: t => int = "eventPhase"
  @get external isTrusted: t => bool = "isTrusted"
  @get external nativeEvent: t => ReactDOMTypes.compositionEvent = "nativeEvent"
  @send external preventDefault: t => unit = "preventDefault"
  @send external isDefaultPrevented: t => bool = "isDefaultPrevented"
  @send external stopPropagation: t => unit = "stopPropagation"
  @send external isPropagationStopped: t => bool = "isPropagationStopped"
  @get external target: t => ReactDOMTypes.eventTarget = "target"
  @get external timeStamp: t => float = "timeStamp"
  @get external type_: t => string = "type"
  @send external persist: t => unit = "persist"
  @get external data: t => string = "data"
}

module Keyboard: {
  type tag
  type t = synthetic<tag>
  @get external bubbles: t => bool = "bubbles"
  @get external cancelable: t => bool = "cancelable"
  @get external currentTarget: t => ReactDOMTypes.element = "currentTarget"
  @get external defaultPrevented: t => bool = "defaultPrevented"
  @get external eventPhase: t => int = "eventPhase"
  @get external isTrusted: t => bool = "isTrusted"

  /** A plain `Event` when the browser fills in the field, e.g. Chrome's autofill. `code`, `keyCode`, `which` and the modifier keys are `undefined` then. */
  @get external nativeEvent: t => ReactDOMTypes.keyboardEvent = "nativeEvent"

  @send external preventDefault: t => unit = "preventDefault"
  @send external isDefaultPrevented: t => bool = "isDefaultPrevented"
  @send external stopPropagation: t => unit = "stopPropagation"
  @send external isPropagationStopped: t => bool = "isPropagationStopped"
  @get external target: t => ReactDOMTypes.eventTarget = "target"
  @get external timeStamp: t => float = "timeStamp"
  @get external type_: t => string = "type"
  @send external persist: t => unit = "persist"
  @get external altKey: t => bool = "altKey"
  @get external charCode: t => int = "charCode"
  @get external code: t => string = "code"
  @get external ctrlKey: t => bool = "ctrlKey"

  @send
  external getModifierState: (t, string) => bool = "getModifierState"

  @get external key: t => string = "key"
  @get external keyCode: t => int = "keyCode"
  @get external locale: t => string = "locale"
  @get external location: t => int = "location"
  @get external metaKey: t => bool = "metaKey"
  @get external repeat: t => bool = "repeat"
  @get external shiftKey: t => bool = "shiftKey"
  @get external which: t => int = "which"
}

module Focus: {
  type tag
  type t = synthetic<tag>
  @get external bubbles: t => bool = "bubbles"
  @get external cancelable: t => bool = "cancelable"
  @get external currentTarget: t => ReactDOMTypes.element = "currentTarget"
  @get external defaultPrevented: t => bool = "defaultPrevented"
  @get external eventPhase: t => int = "eventPhase"
  @get external isTrusted: t => bool = "isTrusted"
  @get external nativeEvent: t => ReactDOMTypes.focusEvent = "nativeEvent"
  @send external preventDefault: t => unit = "preventDefault"
  @send external isDefaultPrevented: t => bool = "isDefaultPrevented"
  @send external stopPropagation: t => unit = "stopPropagation"
  @send external isPropagationStopped: t => bool = "isPropagationStopped"
  @get external target: t => ReactDOMTypes.eventTarget = "target"
  @get external timeStamp: t => float = "timeStamp"
  @get external type_: t => string = "type"
  @send external persist: t => unit = "persist"

  @get @return(nullable)
  external relatedTarget: t => option<ReactDOMTypes.eventTarget> = "relatedTarget"
}

module Form: {
  type tag
  type t = synthetic<tag>
  @get external bubbles: t => bool = "bubbles"
  @get external cancelable: t => bool = "cancelable"
  @get external currentTarget: t => ReactDOMTypes.element = "currentTarget"
  @get external defaultPrevented: t => bool = "defaultPrevented"
  @get external eventPhase: t => int = "eventPhase"
  @get external isTrusted: t => bool = "isTrusted"
  @get external nativeEvent: t => ReactDOMTypes.event = "nativeEvent"
  @send external preventDefault: t => unit = "preventDefault"
  @send external isDefaultPrevented: t => bool = "isDefaultPrevented"
  @send external stopPropagation: t => unit = "stopPropagation"
  @send external isPropagationStopped: t => bool = "isPropagationStopped"
  @get external target: t => ReactDOMTypes.eventTarget = "target"
  @get external timeStamp: t => float = "timeStamp"
  @get external type_: t => string = "type"
  @send external persist: t => unit = "persist"
}

module Mouse: {
  type tag
  type t = synthetic<tag>
  @get external bubbles: t => bool = "bubbles"
  @get external cancelable: t => bool = "cancelable"
  @get external currentTarget: t => ReactDOMTypes.element = "currentTarget"
  @get external defaultPrevented: t => bool = "defaultPrevented"
  @get external eventPhase: t => int = "eventPhase"
  @get external isTrusted: t => bool = "isTrusted"
  @get external nativeEvent: t => ReactDOMTypes.mouseEvent = "nativeEvent"
  @send external preventDefault: t => unit = "preventDefault"
  @send external isDefaultPrevented: t => bool = "isDefaultPrevented"
  @send external stopPropagation: t => unit = "stopPropagation"
  @send external isPropagationStopped: t => bool = "isPropagationStopped"
  @get external target: t => ReactDOMTypes.eventTarget = "target"
  @get external timeStamp: t => float = "timeStamp"
  @get external type_: t => string = "type"
  @send external persist: t => unit = "persist"
  @get external altKey: t => bool = "altKey"
  @get external button: t => int = "button"
  @get external buttons: t => int = "buttons"
  @get external clientX: t => int = "clientX"
  @get external clientY: t => int = "clientY"
  @get external ctrlKey: t => bool = "ctrlKey"

  @send
  external getModifierState: (t, string) => bool = "getModifierState"

  @get external metaKey: t => bool = "metaKey"
  @get external movementX: t => int = "movementX"
  @get external movementY: t => int = "movementY"
  @get external pageX: t => int = "pageX"
  @get external pageY: t => int = "pageY"

  @get @return(nullable)
  external relatedTarget: t => option<ReactDOMTypes.eventTarget> = "relatedTarget"

  @get external screenX: t => int = "screenX"
  @get external screenY: t => int = "screenY"
  @get external shiftKey: t => bool = "shiftKey"
}

module Pointer: {
  type tag
  type t = synthetic<tag>

  // Event
  @get external type_: t => string = "type"
  @get external target: t => ReactDOMTypes.eventTarget = "target"
  @get external currentTarget: t => ReactDOMTypes.element = "currentTarget"

  @get external eventPhase: t => int = "eventPhase"

  @send external stopPropagation: t => unit = "stopPropagation" // aka cancelBubble
  @get external bubbles: t => bool = "bubbles"
  @get external cancelable: t => bool = "cancelable"
  @send external preventDefault: t => unit = "preventDefault"
  @get external defaultPrevented: t => bool = "defaultPrevented"

  @get external isTrusted: t => bool = "isTrusted"
  @get external timeStamp: t => float = "timeStamp"

  // SyntheticEvent
  @get external nativeEvent: t => ReactDOMTypes.pointerEvent = "nativeEvent"
  @send external isDefaultPrevented: t => bool = "isDefaultPrevented"
  @send external isPropagationStopped: t => bool = "isPropagationStopped"
  @send external persist: t => unit = "persist"

  // UIEvent
  @get external detail: t => int = "detail"

  /** `None` when the native event has no view, e.g. for scroll events and events created by scripts. */
  @get @return(nullable) external view: t => option<ReactDOMTypes.window> = "view"

  // MouseEvent
  @get external screenX: t => int = "screenX"
  @get external screenY: t => int = "screenY"
  @get external clientX: t => int = "clientX"
  @get external clientY: t => int = "clientY"
  @get external pageX: t => int = "pageX"
  @get external pageY: t => int = "pageY"
  @get external movementX: t => int = "movementX"
  @get external movementY: t => int = "movementY"

  @get external ctrlKey: t => bool = "ctrlKey"
  @get external shiftKey: t => bool = "shiftKey"
  @get external altKey: t => bool = "altKey"
  @get external metaKey: t => bool = "metaKey"

  @send
  external getModifierState: (t, string) => bool = "getModifierState"

  @get external button: t => int = "button"
  @get external buttons: t => int = "buttons"

  @get @return(nullable)
  external relatedTarget: t => option<ReactDOMTypes.eventTarget> = "relatedTarget"

  // PointerEvent
  @get external pointerId: t => int = "pointerId"
  @get external width: t => float = "width"
  @get external height: t => float = "height"
  @get external pressure: t => float = "pressure"
  @get external tangentialPressure: t => float = "tangentialPressure"
  @get external tiltX: t => int = "tiltX"
  @get external tiltY: t => int = "tiltY"
  @get external twist: t => int = "twist"
  @get external pointerType: t => string = "pointerType"
  @get external isPrimary: t => bool = "isPrimary"
}

module Selection: {
  type tag
  type t = synthetic<tag>
  @get external bubbles: t => bool = "bubbles"
  @get external cancelable: t => bool = "cancelable"
  @get external currentTarget: t => ReactDOMTypes.element = "currentTarget"
  @get external defaultPrevented: t => bool = "defaultPrevented"
  @get external eventPhase: t => int = "eventPhase"
  @get external isTrusted: t => bool = "isTrusted"
  @get external nativeEvent: t => ReactDOMTypes.event = "nativeEvent"
  @send external preventDefault: t => unit = "preventDefault"
  @send external isDefaultPrevented: t => bool = "isDefaultPrevented"
  @send external stopPropagation: t => unit = "stopPropagation"
  @send external isPropagationStopped: t => bool = "isPropagationStopped"
  @get external target: t => ReactDOMTypes.eventTarget = "target"
  @get external timeStamp: t => float = "timeStamp"
  @get external type_: t => string = "type"
  @send external persist: t => unit = "persist"
}

module Touch: {
  type tag
  type t = synthetic<tag>
  @get external bubbles: t => bool = "bubbles"
  @get external cancelable: t => bool = "cancelable"
  @get external currentTarget: t => ReactDOMTypes.element = "currentTarget"
  @get external defaultPrevented: t => bool = "defaultPrevented"
  @get external eventPhase: t => int = "eventPhase"
  @get external isTrusted: t => bool = "isTrusted"
  @get external nativeEvent: t => ReactDOMTypes.touchEvent = "nativeEvent"
  @send external preventDefault: t => unit = "preventDefault"
  @send external isDefaultPrevented: t => bool = "isDefaultPrevented"
  @send external stopPropagation: t => unit = "stopPropagation"
  @send external isPropagationStopped: t => bool = "isPropagationStopped"
  @get external target: t => ReactDOMTypes.eventTarget = "target"
  @get external timeStamp: t => float = "timeStamp"
  @get external type_: t => string = "type"
  @send external persist: t => unit = "persist"
  @get external altKey: t => bool = "altKey"
  @get external changedTouches: t => ReactDOMTypes.touchList = "changedTouches"
  @get external ctrlKey: t => bool = "ctrlKey"

  @send
  external getModifierState: (t, string) => bool = "getModifierState"

  @get external metaKey: t => bool = "metaKey"
  @get external shiftKey: t => bool = "shiftKey"
  @get external targetTouches: t => ReactDOMTypes.touchList = "targetTouches"
  @get external touches: t => ReactDOMTypes.touchList = "touches"
}

module UI: {
  type tag
  type t = synthetic<tag>
  @get external bubbles: t => bool = "bubbles"
  @get external cancelable: t => bool = "cancelable"
  @get external currentTarget: t => ReactDOMTypes.element = "currentTarget"
  @get external defaultPrevented: t => bool = "defaultPrevented"
  @get external eventPhase: t => int = "eventPhase"
  @get external isTrusted: t => bool = "isTrusted"
  @get external nativeEvent: t => ReactDOMTypes.event = "nativeEvent"
  @send external preventDefault: t => unit = "preventDefault"
  @send external isDefaultPrevented: t => bool = "isDefaultPrevented"
  @send external stopPropagation: t => unit = "stopPropagation"
  @send external isPropagationStopped: t => bool = "isPropagationStopped"
  @get external target: t => ReactDOMTypes.eventTarget = "target"
  @get external timeStamp: t => float = "timeStamp"
  @get external type_: t => string = "type"
  @send external persist: t => unit = "persist"

  /** `None` for scroll events, whose native event has no detail. */
  @get @return(nullable) external detail: t => option<int> = "detail"

  /** `None` when the native event has no view, e.g. for scroll events and events created by scripts. */
  @get @return(nullable) external view: t => option<ReactDOMTypes.window> = "view"
}

module Wheel: {
  type tag
  type t = synthetic<tag>
  @get external bubbles: t => bool = "bubbles"
  @get external cancelable: t => bool = "cancelable"
  @get external currentTarget: t => ReactDOMTypes.element = "currentTarget"
  @get external defaultPrevented: t => bool = "defaultPrevented"
  @get external eventPhase: t => int = "eventPhase"
  @get external isTrusted: t => bool = "isTrusted"
  @get external nativeEvent: t => ReactDOMTypes.wheelEvent = "nativeEvent"
  @send external preventDefault: t => unit = "preventDefault"
  @send external isDefaultPrevented: t => bool = "isDefaultPrevented"
  @send external stopPropagation: t => unit = "stopPropagation"
  @send external isPropagationStopped: t => bool = "isPropagationStopped"
  @get external target: t => ReactDOMTypes.eventTarget = "target"
  @get external timeStamp: t => float = "timeStamp"
  @get external type_: t => string = "type"
  @send external persist: t => unit = "persist"
  @get external deltaMode: t => int = "deltaMode"
  @get external deltaX: t => float = "deltaX"
  @get external deltaY: t => float = "deltaY"
  @get external deltaZ: t => float = "deltaZ"
}

module Media: {
  type tag
  type t = synthetic<tag>
  @get external bubbles: t => bool = "bubbles"
  @get external cancelable: t => bool = "cancelable"
  @get external currentTarget: t => ReactDOMTypes.element = "currentTarget"
  @get external defaultPrevented: t => bool = "defaultPrevented"
  @get external eventPhase: t => int = "eventPhase"
  @get external isTrusted: t => bool = "isTrusted"
  @get external nativeEvent: t => ReactDOMTypes.event = "nativeEvent"
  @send external preventDefault: t => unit = "preventDefault"
  @send external isDefaultPrevented: t => bool = "isDefaultPrevented"
  @send external stopPropagation: t => unit = "stopPropagation"
  @send external isPropagationStopped: t => bool = "isPropagationStopped"
  @get external target: t => ReactDOMTypes.eventTarget = "target"
  @get external timeStamp: t => float = "timeStamp"
  @get external type_: t => string = "type"
  @send external persist: t => unit = "persist"
}

module Image: {
  type tag
  type t = synthetic<tag>
  @get external bubbles: t => bool = "bubbles"
  @get external cancelable: t => bool = "cancelable"
  @get external currentTarget: t => ReactDOMTypes.element = "currentTarget"
  @get external defaultPrevented: t => bool = "defaultPrevented"
  @get external eventPhase: t => int = "eventPhase"
  @get external isTrusted: t => bool = "isTrusted"
  @get external nativeEvent: t => ReactDOMTypes.event = "nativeEvent"
  @send external preventDefault: t => unit = "preventDefault"
  @send external isDefaultPrevented: t => bool = "isDefaultPrevented"
  @send external stopPropagation: t => unit = "stopPropagation"
  @send external isPropagationStopped: t => bool = "isPropagationStopped"
  @get external target: t => ReactDOMTypes.eventTarget = "target"
  @get external timeStamp: t => float = "timeStamp"
  @get external type_: t => string = "type"
  @send external persist: t => unit = "persist"
}

module Animation: {
  type tag
  type t = synthetic<tag>
  @get external bubbles: t => bool = "bubbles"
  @get external cancelable: t => bool = "cancelable"
  @get external currentTarget: t => ReactDOMTypes.element = "currentTarget"
  @get external defaultPrevented: t => bool = "defaultPrevented"
  @get external eventPhase: t => int = "eventPhase"
  @get external isTrusted: t => bool = "isTrusted"
  @get external nativeEvent: t => ReactDOMTypes.animationEvent = "nativeEvent"
  @send external preventDefault: t => unit = "preventDefault"
  @send external isDefaultPrevented: t => bool = "isDefaultPrevented"
  @send external stopPropagation: t => unit = "stopPropagation"
  @send external isPropagationStopped: t => bool = "isPropagationStopped"
  @get external target: t => ReactDOMTypes.eventTarget = "target"
  @get external timeStamp: t => float = "timeStamp"
  @get external type_: t => string = "type"
  @send external persist: t => unit = "persist"
  @get external animationName: t => string = "animationName"
  @get external pseudoElement: t => string = "pseudoElement"
  @get external elapsedTime: t => float = "elapsedTime"
}

module Transition: {
  type tag
  type t = synthetic<tag>
  @get external bubbles: t => bool = "bubbles"
  @get external cancelable: t => bool = "cancelable"
  @get external currentTarget: t => ReactDOMTypes.element = "currentTarget"
  @get external defaultPrevented: t => bool = "defaultPrevented"
  @get external eventPhase: t => int = "eventPhase"
  @get external isTrusted: t => bool = "isTrusted"
  @get external nativeEvent: t => ReactDOMTypes.transitionEvent = "nativeEvent"
  @send external preventDefault: t => unit = "preventDefault"
  @send external isDefaultPrevented: t => bool = "isDefaultPrevented"
  @send external stopPropagation: t => unit = "stopPropagation"
  @send external isPropagationStopped: t => bool = "isPropagationStopped"
  @get external target: t => ReactDOMTypes.eventTarget = "target"
  @get external timeStamp: t => float = "timeStamp"
  @get external type_: t => string = "type"
  @send external persist: t => unit = "persist"

  /** React only sets this for `onTransitionEnd`. For the other transition events, read it from `nativeEvent`. */
  @get external propertyName: t => string = "propertyName"

  /** React only sets this for `onTransitionEnd`. For the other transition events, read it from `nativeEvent`. */
  @get external pseudoElement: t => string = "pseudoElement"

  /** React only sets this for `onTransitionEnd`. For the other transition events, read it from `nativeEvent`. */
  @get external elapsedTime: t => float = "elapsedTime"
}

module Toggle: {
  type tag
  type t = synthetic<tag>
  @get external bubbles: t => bool = "bubbles"
  @get external cancelable: t => bool = "cancelable"
  @get external currentTarget: t => ReactDOMTypes.element = "currentTarget"
  @get external defaultPrevented: t => bool = "defaultPrevented"
  @get external eventPhase: t => int = "eventPhase"
  @get external isTrusted: t => bool = "isTrusted"
  @get external nativeEvent: t => ReactDOMTypes.toggleEvent = "nativeEvent"
  @send external preventDefault: t => unit = "preventDefault"
  @send external isDefaultPrevented: t => bool = "isDefaultPrevented"
  @send external stopPropagation: t => unit = "stopPropagation"
  @send external isPropagationStopped: t => bool = "isPropagationStopped"
  @get external target: t => ReactDOMTypes.eventTarget = "target"
  @get external timeStamp: t => float = "timeStamp"
  @get external type_: t => string = "type"
  @send external persist: t => unit = "persist"
  @get external oldState: t => [#closed | #"open"] = "oldState"
  @get external newState: t => [#closed | #"open"] = "newState"

  /** The element that triggered the toggle. Available in React 19.3 and later. */
  @get @return(nullable)
  external source: t => option<ReactDOMTypes.element> = "source"
}
