// A says Alpha extends Middle, B says Middle extends Base and Base extends
// Alpha. The contradiction goes through Base, which has no case.
module A = {
  @instanceOf("Middle") type middle
  @instanceOf("Alpha") type alpha = private middle
}

module B = {
  @instanceOf("Alpha") type alpha
  @instanceOf("Base") type base = private alpha
  @instanceOf("Middle") type middle = private base
}

module Other = {
  @instanceOf("Event") type event
}

@unboxed type t = Event(Other.event) | Alpha(A.alpha) | Middle(B.middle)
