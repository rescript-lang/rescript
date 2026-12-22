module W = {
  @instanceOf("Date") type date
  @instanceOf("RegExp") type regexp
  let test = (_: regexp) => ()
}

// Two unrelated classes get no class note
let test = (date: W.date) => W.test(date)
