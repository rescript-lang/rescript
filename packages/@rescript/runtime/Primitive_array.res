external length: array<'a> => int = "%array_length"
external getUnsafe: (array<'a>, int) => 'a = "%array_unsafe_get"
external setUnsafe: (array<'a>, int, 'a) => unit = "%array_unsafe_set"

let get = (xs, index) =>
  if index < 0 || index >= length(xs) {
    throw(Invalid_argument("index out of bounds"))
  } else {
    xs->getUnsafe(index)
  }

@new external makeUninitializedUnsafe: int => array<'a> = "Array"

// The compiler calls this for array spreads. The name is also part of the v0 AST
// for PPXes (see compiler/ast0/ast_mapper_to0.ml), so it must not change.
let spread = arrays => {
  let arraysLength = length(arrays)
  let resultLength = ref(0)
  for i in 0 to arraysLength - 1 {
    resultLength.contents = resultLength.contents + length(getUnsafe(arrays, i))
  }

  let result = makeUninitializedUnsafe(resultLength.contents)
  resultLength.contents = 0
  for i in 0 to arraysLength - 1 {
    let array = getUnsafe(arrays, i)
    for j in 0 to length(array) - 1 {
      setUnsafe(result, resultLength.contents, getUnsafe(array, j))
      resultLength.contents = resultLength.contents + 1
    }
  }
  result
}
