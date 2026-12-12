/* Copyright (C) 2015-2016 Bloomberg Finance L.P.
 * Copyright (C) 2017- Hongbo Zhang, Authors of ReScript
 *
 * SPDX-License-Identifier: MIT
 */

// The DOM classes that events refer to. They state every superclass, so they
// coerce with `:>` to the declarations of DOM bindings that state the same
// classes.
@instanceOf("EventTarget") type eventTarget
@instanceOf("Node") type node = private eventTarget
@instanceOf("Element") type element = private node

type synthetic<'a>

module MakeEventWithType = (
  Type: {
    type t
  },
) => {
  @get external bubbles: Type.t => bool = "bubbles"
  @get external cancelable: Type.t => bool = "cancelable"
  @get external currentTarget: Type.t => {..} = "currentTarget"

  /* Should return an EventTarget */
  @get external defaultPrevented: Type.t => bool = "defaultPrevented"
  @get external eventPhase: Type.t => int = "eventPhase"
  @get external isTrusted: Type.t => bool = "isTrusted"
  @get external nativeEvent: Type.t => {..} = "nativeEvent"

  /* Should return an Event */
  @send external preventDefault: Type.t => unit = "preventDefault"

  @send external isDefaultPrevented: Type.t => bool = "isDefaultPrevented"

  @send external stopPropagation: Type.t => unit = "stopPropagation"

  @send external isPropagationStopped: Type.t => bool = "isPropagationStopped"

  @get external target: Type.t => {..} = "target"

  /* Should return an EventTarget */
  @get external timeStamp: Type.t => float = "timeStamp"
  @get external type_: Type.t => string = "type"
  @send external persist: Type.t => unit = "persist"
}

module Synthetic = {
  type tag
  type t = synthetic<tag>

  @get external bubbles: synthetic<'a> => bool = "bubbles"
  @get external cancelable: synthetic<'a> => bool = "cancelable"
  @get external currentTarget: synthetic<'a> => {..} = "currentTarget"
  /* Should return an EventTarget */

  @get external defaultPrevented: synthetic<'a> => bool = "defaultPrevented"

  @get external eventPhase: synthetic<'a> => int = "eventPhase"
  @get external isTrusted: synthetic<'a> => bool = "isTrusted"
  @get external nativeEvent: synthetic<'a> => {..} = "nativeEvent"

  /* Should return an Event */
  @send external preventDefault: synthetic<'a> => unit = "preventDefault"

  @send external isDefaultPrevented: synthetic<'a> => bool = "isDefaultPrevented"

  @send external stopPropagation: synthetic<'a> => unit = "stopPropagation"

  @send external isPropagationStopped: synthetic<'a> => bool = "isPropagationStopped"

  @get external target: synthetic<'a> => {..} = "target"

  /* Should return an EventTarget */
  @get external timeStamp: synthetic<'a> => float = "timeStamp"
  @get external type_: synthetic<'a> => string = "type"
  @send external persist: synthetic<'a> => unit = "persist"
}

/* Cast any event type to the general synthetic type. This is safe, since synthetic is more general */
external toSyntheticEvent: synthetic<'a> => Synthetic.t = "%identity"

module Clipboard = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({type t = t})

  @get external clipboardData: t => {..} = "clipboardData"
  /* Should return a DataTransfer */
}

module Composition = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({type t = t})

  @get external data: t => string = "data"
}

module Keyboard = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({type t = t})

  @get external altKey: t => bool = "altKey"
  @get external charCode: t => int = "charCode"
  @get external ctrlKey: t => bool = "ctrlKey"

  @send external getModifierState: (t, string) => bool = "getModifierState"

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

  include MakeEventWithType({type t = t})

  @get @return(nullable) external relatedTarget: t => option<{..}> = "relatedTarget"
  /* Should return an EventTarget */
}

module Form = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({type t = t})
}

module Mouse = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({type t = t})

  @get external altKey: t => bool = "altKey"
  @get external button: t => int = "button"
  @get external buttons: t => int = "buttons"
  @get external clientX: t => int = "clientX"
  @get external clientY: t => int = "clientY"
  @get external ctrlKey: t => bool = "ctrlKey"

  @get external getModifierState: (t => string) => bool = "getModifierState"

  @get external metaKey: t => bool = "metaKey"
  @get external movementX: t => int = "movementX"
  @get external movementY: t => int = "movementY"
  @get external pageX: t => int = "pageX"
  @get external pageY: t => int = "pageY"

  @get @return(nullable) external relatedTarget: t => option<{..}> = "relatedTarget"

  /* Should return an EventTarget */
  @get external screenX: t => int = "screenX"
  @get external screenY: t => int = "screenY"
  @get external shiftKey: t => bool = "shiftKey"
}

module Pointer = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({type t = t})

  /* UIEvent */
  @get @get
  external detail: t => int = "detail"

  /* external view : t -> Window = "view" */
  /* Should return DOMAbstractView/WindowProxy */

  /* MouseEvent */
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

  @get external getModifierState: (t => string) => bool = "getModifierState"

  @get external button: t => int = "button"
  @get external buttons: t => int = "buttons"

  @get @return(nullable) external relatedTarget: t => option<{..}> = "relatedTarget"
  /* Should return an EventTarget */

  /* PointerEvent */
  /* external pointerId : t -> int = "pointerId" [@@get] */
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

  include MakeEventWithType({type t = t})
}

module Touch = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({type t = t})

  @get external altKey: t => bool = "altKey"
  @get external changedTouches: t => {..} = "changedTouches"
  /* Should return a TouchList */

  @get external ctrlKey: t => bool = "ctrlKey"

  @send external getModifierState: (t => string) => bool = "getModifierState"

  @get external metaKey: t => bool = "metaKey"
  @get external shiftKey: t => bool = "shiftKey"
  @get external targetTouches: t => {..} = "targetTouches"
  /* Should return a TouchList */

  @get external touches: t => {..} = "touches"
  /* Should return a TouchList */
}

module UI = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({type t = t})

  @get external detail: t => int = "detail"
  /* external view : t -> Window = "view" [@@get] */
  /* Should return DOMAbstractView/WindowProxy */
}

module Wheel = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({type t = t})

  @get external deltaMode: t => int = "deltaMode"
  @get external deltaX: t => float = "deltaX"
  @get external deltaY: t => float = "deltaY"
  @get external deltaZ: t => float = "deltaZ"
}

module Media = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({type t = t})
}

module Image = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({type t = t})
}

module Animation = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({type t = t})

  @get external animationName: t => string = "animationName"
  @get external pseudoElement: t => string = "pseudoElement"
  @get external elapsedTime: t => float = "elapsedTime"
}

module Transition = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({type t = t})

  @get external propertyName: t => string = "propertyName"
  @get external pseudoElement: t => string = "pseudoElement"
  @get external elapsedTime: t => float = "elapsedTime"
}

module Toggle = {
  type tag
  type t = synthetic<tag>

  include MakeEventWithType({type t = t})

  @get external oldState: t => [#closed | #"open"] = "oldState"
  @get external newState: t => [#closed | #"open"] = "newState"

  /** The element that triggered the toggle. Available in React 19.3 and later. */
  @get @return(nullable) external source: t => option<element> = "source"
}
