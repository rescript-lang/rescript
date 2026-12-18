// Not in the package of Outside.res, whose class has no path from here

let kind = (value: Outside.value) =>
  switch value {
  | Outside(_) => "outside"
  | Plain(_) => "plain"
  }
