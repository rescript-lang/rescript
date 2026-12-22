// In a signature, @inline must carry the constant.
module type S = {
  @inline(never) let q: int
  @inline let r: int
}
