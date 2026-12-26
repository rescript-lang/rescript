// The classes Middle of Left.res and Right.res are two classes with the same
// path as it is written, so Base is a superclass of Beta and not its subclass

@unboxed
type value =
  | Base(Left.base)
  | Beta(Right.beta)

let kind = value =>
  switch value {
  | Base(_) => "base"
  | Beta(_) => "beta"
  }

// The Middle of Right.res extends Base, and Base extends the Middle of
// Left.res, another class: Middle is a subclass of Base and not its
// superclass too
@unboxed
type crossed =
  | Base(Left.base)
  | Middle(Right.middle)

let crossedKind = crossed =>
  switch crossed {
  | Base(_) => "base"
  | Middle(_) => "middle"
  }
