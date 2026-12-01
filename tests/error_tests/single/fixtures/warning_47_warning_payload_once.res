@@warning(3)
@@ppwarning("reported once")

@warning(3) let x = 1
@warnerror("bad!") let y = 1
let z = @warning(3) 1
module M = @warning(3) {}
