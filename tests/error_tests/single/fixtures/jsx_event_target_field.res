// An event target is a class type, not an open object
let onChange = (event: JsxEvent.Form.t): string => (event->JsxEvent.Form.target)["value"]
