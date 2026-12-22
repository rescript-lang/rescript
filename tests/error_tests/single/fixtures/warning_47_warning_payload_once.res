@@warning(3)
@@ppwarning("reported once")

@warning(3) let x = 1
@warnerror("bad!") let y = 1
let z = @warning(3) 1
module M = @warning(3) {}

@warning(3)
module rec R: {
  let a: int
} = {
  let a = 1
}
