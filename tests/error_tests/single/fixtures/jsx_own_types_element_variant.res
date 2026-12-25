// The JSX module's element is a variant, so the hint is about its constructors
module React = {
  type element = Empty | Line
}

let x: React.element = "Line"
