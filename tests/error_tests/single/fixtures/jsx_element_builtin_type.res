// The JSX module renders to strings. A mismatch with a string is not
// necessarily about JSX, so the error doesn't suggest a JSX conversion.
module React = {
  type element = string
}

let x: string = 1
