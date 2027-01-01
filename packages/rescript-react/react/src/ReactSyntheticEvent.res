/***
Bindings for the part of React's synthetic event API that doesn't depend on React DOM.

React DOM and React Native pass synthetic events to event handlers. This module binds the members that both always provide, so code that isn't tied to React DOM can use it.

`ReactEvent` in `@rescript/react-dom` builds on this module: `ReactEvent.Synthetic` adds the members that React DOM always sets but React Native may leave undefined (`bubbles`, `cancelable`, `defaultPrevented`, `eventPhase`, `isTrusted`, `target` and `type_`), and modules such as `ReactEvent.Mouse` add the DOM event types.

A renderer binding defines an event type as `synthetic<someTag>`, and the functions below then work on it:

```
type pressTag
type pressEvent = ReactSyntheticEvent.synthetic<pressTag>

let handlePress = (event: pressEvent) => {
  ReactSyntheticEvent.preventDefault(event)
  ReactSyntheticEvent.stopPropagation(event)
}
```
*/

/** The representation of every synthetic event. Use `synthetic` instead. */
type event<'a>

/** A synthetic event. The type parameter tags the kind of event: `ReactEvent.Mouse.t`, for example, is `synthetic<ReactEvent.dom<ReactEvent.Mouse.tag>>`. */
type synthetic<'a> = event<'a>

type tag

/** A synthetic event of any kind. */
type t = synthetic<tag>

/** The element the handler is attached to. Its type depends on the renderer. */
@get
external currentTarget: synthetic<'a> => {..} = "currentTarget"

/** The underlying event from the renderer. Its type depends on the renderer. */
@get
external nativeEvent: synthetic<'a> => {..} = "nativeEvent"

@send external preventDefault: synthetic<'a> => unit = "preventDefault"
@send external isDefaultPrevented: synthetic<'a> => bool = "isDefaultPrevented"
@send external stopPropagation: synthetic<'a> => unit = "stopPropagation"
@send external isPropagationStopped: synthetic<'a> => bool = "isPropagationStopped"
@get external timeStamp: synthetic<'a> => float = "timeStamp"
@send external persist: synthetic<'a> => unit = "persist"

/** Casts any synthetic event to the general `t`. This is safe, since `t` is more general. */
external toSyntheticEvent: synthetic<'a> => t = "%identity"
