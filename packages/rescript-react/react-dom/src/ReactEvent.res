/* The part of synthetic events that doesn't depend on React DOM lives in `ReactSyntheticEvent` (@rescript/react).
 This module adds the DOM-specific members and event types on top of it. */

/** Marks an event as one of React DOM's. Functions of `ReactSyntheticEvent` accept such events, but the functions
 below don't accept the events of other renderers, whose `currentTarget`, for example, isn't a DOM element. */
type dom<'kind>

/* This names `event` rather than its alias `ReactSyntheticEvent.synthetic`: with one more alias, editor completion
 on some events never returns (a bug in how the compiler's editor analysis resolves aliases). */
type synthetic<'kind> = ReactSyntheticEvent.event<dom<'kind>>

module MakeEventWithType = (
  Type: {
    type t
    type nativeEvent
  },
) => {
  @get external bubbles: Type.t => bool = "bubbles"
  @get external cancelable: Type.t => bool = "cancelable"

  @get
  external currentTarget: Type.t => ReactDOMTypes.element = "currentTarget"

  @get external defaultPrevented: Type.t => bool = "defaultPrevented"
  @get external eventPhase: Type.t => int = "eventPhase"
  @get external isTrusted: Type.t => bool = "isTrusted"
  @get external nativeEvent: Type.t => Type.nativeEvent = "nativeEvent"
  @send external preventDefault: Type.t => unit = "preventDefault"

  @send
  external isDefaultPrevented: Type.t => bool = "isDefaultPrevented"

  @send external stopPropagation: Type.t => unit = "stopPropagation"

  @send
  external isPropagationStopped: Type.t => bool = "isPropagationStopped"

  @get external target: Type.t => ReactDOMTypes.eventTarget = "target"
  @get external timeStamp: Type.t => float = "timeStamp"
  @get external type_: Type.t => string = "type"
  @send external persist: Type.t => unit = "persist"
}

/* This doesn't include ReactSyntheticEvent, whose functions accept the events of every renderer. */
module Synthetic = {
  type tag
  type t = synthetic<tag>

  @send external preventDefault: synthetic<'a> => unit = "preventDefault"
  @send external isDefaultPrevented: synthetic<'a> => bool = "isDefaultPrevented"
  @send external stopPropagation: synthetic<'a> => unit = "stopPropagation"
  @send external isPropagationStopped: synthetic<'a> => bool = "isPropagationStopped"
  @get external timeStamp: synthetic<'a> => float = "timeStamp"
  @send external persist: synthetic<'a> => unit = "persist"

  /* With React DOM, these are DOM classes. */
  @get external currentTarget: synthetic<'a> => ReactDOMTypes.element = "currentTarget"
  @get external nativeEvent: synthetic<'a> => ReactDOMTypes.event = "nativeEvent"

  /* React DOM always sets these, but other renderers (e.g. React Native) may leave them undefined,
   so they aren't part of ReactSyntheticEvent. */
  @get external bubbles: synthetic<'a> => bool = "bubbles"
  @get external cancelable: synthetic<'a> => bool = "cancelable"
  @get external defaultPrevented: synthetic<'a> => bool = "defaultPrevented"
  @get external eventPhase: synthetic<'a> => int = "eventPhase"
  @get external isTrusted: synthetic<'a> => bool = "isTrusted"
  @get external target: synthetic<'a> => ReactDOMTypes.eventTarget = "target"
  @get external type_: synthetic<'a> => string = "type"
}

/* Casts any event of React DOM to the general `Synthetic.t`. This is safe, since `Synthetic.t` is more general.
 To get a `ReactSyntheticEvent.t`, use `ReactSyntheticEvent.toSyntheticEvent`. */
external toSyntheticEvent: synthetic<'a> => Synthetic.t = "%identity"

module Clipboard = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({
    type t = t
    type nativeEvent = ReactDOMTypes.clipboardEvent
  })

  @get external clipboardData: t => ReactDOMTypes.dataTransfer = "clipboardData"
}

module Composition = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({
    type t = t
    type nativeEvent = ReactDOMTypes.compositionEvent
  })

  @get external data: t => string = "data"
}

module Keyboard = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({
    type t = t
    type nativeEvent = ReactDOMTypes.keyboardEvent
  })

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

module Focus = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({
    type t = t
    type nativeEvent = ReactDOMTypes.focusEvent
  })

  @get @return(nullable)
  external relatedTarget: t => option<ReactDOMTypes.eventTarget> = "relatedTarget"
}

module Form = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({
    type t = t
    type nativeEvent = ReactDOMTypes.event
  })
}

module Mouse = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({
    type t = t
    type nativeEvent = ReactDOMTypes.mouseEvent
  })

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

module Pointer = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({
    type t = t
    type nativeEvent = ReactDOMTypes.pointerEvent
  })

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

module Selection = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({
    type t = t
    type nativeEvent = ReactDOMTypes.event
  })
}

module Touch = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({
    type t = t
    type nativeEvent = ReactDOMTypes.touchEvent
  })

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

module UI = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({
    type t = t
    type nativeEvent = ReactDOMTypes.event
  })

  /** `None` for scroll events, whose native event has no detail. */
  @get @return(nullable) external detail: t => option<int> = "detail"

  /** `None` when the native event has no view, e.g. for scroll events and events created by scripts. */
  @get @return(nullable) external view: t => option<ReactDOMTypes.window> = "view"
}

module Wheel = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({
    type t = t
    type nativeEvent = ReactDOMTypes.wheelEvent
  })

  @get external deltaMode: t => int = "deltaMode"
  @get external deltaX: t => float = "deltaX"
  @get external deltaY: t => float = "deltaY"
  @get external deltaZ: t => float = "deltaZ"
}

module Media = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({
    type t = t
    type nativeEvent = ReactDOMTypes.event
  })
}

module Image = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({
    type t = t
    type nativeEvent = ReactDOMTypes.event
  })
}

module Animation = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({
    type t = t
    type nativeEvent = ReactDOMTypes.animationEvent
  })

  @get external animationName: t => string = "animationName"
  @get external pseudoElement: t => string = "pseudoElement"
  @get external elapsedTime: t => float = "elapsedTime"
}

module Transition = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({
    type t = t
    type nativeEvent = ReactDOMTypes.transitionEvent
  })

  /** React only sets this for `onTransitionEnd`. For the other transition events, read it from `nativeEvent`. */
  @get external propertyName: t => string = "propertyName"

  /** React only sets this for `onTransitionEnd`. For the other transition events, read it from `nativeEvent`. */
  @get external pseudoElement: t => string = "pseudoElement"

  /** React only sets this for `onTransitionEnd`. For the other transition events, read it from `nativeEvent`. */
  @get external elapsedTime: t => float = "elapsedTime"
}

module Toggle = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({
    type t = t
    type nativeEvent = ReactDOMTypes.toggleEvent
  })

  @get external oldState: t => [#closed | #"open"] = "oldState"
  @get external newState: t => [#closed | #"open"] = "newState"

  /** The element that triggered the toggle. Available in React 19.3 and later. */
  @get @return(nullable)
  external source: t => option<ReactDOMTypes.element> = "source"
}
