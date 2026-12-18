@instanceOf("Element") type element

module Validated: {
  @notUndefined type t = private element
  let make: element => option<t>
} = {
  @notUndefined type t = element
  let make = element => Some(element)
}

// Validated.t has its class from element, but only Validated makes its values
let skip = (element: element) => (element :> Validated.t)
