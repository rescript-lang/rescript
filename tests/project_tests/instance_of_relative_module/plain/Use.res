// Compiled without a package: the class of Plain.res with its path as it is
// written, and a class of a package by its path in the package

let kind = (value: Plain.value) =>
  switch value {
  | Circle(_) => "circle"
  | Plain(_) => "plain"
  }

let appKind = (value: App.value) =>
  switch value {
  | Circle(_) => "circle"
  | Plain(_) => "plain"
  }
