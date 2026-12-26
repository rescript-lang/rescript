open Mocha
open Test_utils

let epoch = Date.fromTime(0.)
let later = Date.fromTime(60. *. 24. *. 60. *. 60. *. 1000.)
let invalid = Date.fromTime(Float.Constants.nan)

// Dates compare like the floats returned by getTime
describe(__MODULE__, () => {
  test("equal", () => {
    eq(__LOC__, true, epoch == Date.fromTime(0.))
    eq(__LOC__, false, epoch == later)
  })

  test("compare returns -1, 0 or 1", () => {
    eq(__LOC__, 0, compare(epoch, Date.fromTime(0.)))
    eq(__LOC__, 1, compare(later, epoch))
    eq(__LOC__, -1, compare(epoch, later))
  })

  test("an invalid date equals no other date", () => {
    eq(__LOC__, false, invalid == epoch)
    eq(__LOC__, false, epoch == invalid)
    eq(__LOC__, false, invalid == Date.fromTime(Float.Constants.nan))
  })

  // Polymorphic equality returns true for the same object without looking inside
  test("an invalid date equals itself", () => {
    eq(__LOC__, true, invalid == invalid)
  })

  test("an invalid date sorts before valid dates", () => {
    eq(__LOC__, -1, compare(invalid, epoch))
    eq(__LOC__, 1, compare(epoch, invalid))
    eq(__LOC__, 0, compare(invalid, Date.fromTime(Float.Constants.nan)))
  })
})
