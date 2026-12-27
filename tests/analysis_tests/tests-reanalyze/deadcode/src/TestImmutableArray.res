@genType
let testImmutableArrayGet = arr => {
  open ImmutableArray
  Array.get(arr, 3)
}

/*
   type error
   let testImmutableArraySet = arr => ImmutableArray.(Array.set(arr, 3, 4));
 */

let testBeltArrayGet = arr => {
  open Belt
  Array.get(arr, 3)
}

let testBeltArraySet = arr => {
  open Belt
  Array.set(arr, 3, 4)
}

