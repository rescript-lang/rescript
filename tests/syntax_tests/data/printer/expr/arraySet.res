numbers[20] = 10

streetsAddressBookThisIsALongName[streets->Belt.Array.length - 1] = streetWithAVeryVeryVerrrrrrryVeeeeeeeeeryLongName

let f = () => {
  mat1[0] = ma *. m0 +. md *. m1
}

// an assignment as an operand keeps its parentheses, also where it wouldn't
// type check
(xs[0] = 1)->ignore
let isUnit = (xs[0] = 1) == ()
let field = (xs[0] = 1).field
let member = (xs[0] = 1)["member"]
let result = (xs[0] = 1)()
let piped = xs->fns[0](1)
let commented = (xs[0] = 1 /* c */)->ignore
let chained = 2 + (xs[0] = 1) + 3
let chained = 2 + (obj["x"] = 1) + 3
let right = () == (xs[0] = false) ? false : true
let right = () == (obj["x"] = false) ? false : true
let right = () == (record.x = false) ? false : true
let nested = 1 + 2 * (xs[0] = a) - 3
let nested = 1 + 2 * (record.x = a) - 3
let field = (obj["x"] = a).field
let result = (obj["x"] = a)()
let attribute = 1 + (@attr (xs[0] = 1))
let ternary = (xs[0] = a) ? b : c
let ternary = (obj["x"] = a) ? b : c
let ternary = (record.x = a) ? b : c
let commented = (obj["x"] = 1 /* c */)->ignore

// calls written by hand stay calls
Array.set(xs, 0, 1)
let x = Array.get(xs, 0)
let x = Array.get(xs, 0)->Option.map(f)
let f = Array.get(_, 0)
