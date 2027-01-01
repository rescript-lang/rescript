// The events of React DOM are also events for code that supports every renderer

// A handler of any event of any renderer
let handleAny = (event: ReactSyntheticEvent.synthetic<'a>) => {
  event->ReactSyntheticEvent.preventDefault
  event->ReactSyntheticEvent.stopPropagation
}

let handleGeneral = (event: ReactSyntheticEvent.t) => event->ReactSyntheticEvent.preventDefault

// A handler of any event of React DOM
let handleDom = event => event->ReactEvent.Synthetic.preventDefault

let currentTarget = (event: ReactEvent.synthetic<'a>): ReactDOMTypes.element =>
  event->ReactEvent.Synthetic.currentTarget

let handleDomGeneral = (event: ReactEvent.Synthetic.t) =>
  event->ReactEvent.Synthetic.stopPropagation

let button =
  <button
    onClick=handleAny
    onKeyDown=handleAny
    onFocus={event => event->ReactSyntheticEvent.toSyntheticEvent->handleGeneral}
    onDoubleClick=handleDom
    onKeyUp=handleDom
    onMouseEnter={event => currentTarget(event)->ignore}
    onBlur={event => event->ReactEvent.toSyntheticEvent->handleDomGeneral}
  />
