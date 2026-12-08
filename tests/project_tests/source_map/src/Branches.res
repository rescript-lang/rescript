type shape =
  | Circle(float)
  | Rect(float, float)
  | Square(float)
  | Empty
  | Unknown

let area = s =>
  switch s {
  | Circle(r) => 3.14 * r * r
  | Rect(w, h) => w * h
  | Square(x) => x * x
  | Empty => 0.0
  | Unknown => -1.0
  }

let label = s =>
  switch s {
  | Empty => "arm_label_empty"
  | Unknown => "arm_label_unknown"
  | Circle(_) => "arm_label_circle"
  | _ => "arm_label_polygon"
  }

let interleaved = s =>
  switch s {
  | Empty => "arm_inter_empty"
  | Circle(_) => "arm_inter_circle"
  | Rect(_, _) => "arm_inter_rect"
  | Square(_) => "arm_inter_square"
  | Unknown => "arm_inter_unknown"
  }

let classify = n =>
  switch n {
  | 0 => "arm_classify_zero"
  | n if n < 0 => "arm_classify_neg"
  | n if n > 100 => "arm_classify_big"
  | _ => "arm_classify_small"
  }

let opt = o =>
  switch o {
  | Some(Some(x)) => x + 1
  | Some(None) => 0
  | None => -1
  }

let lst = l =>
  switch l {
  | list{} => "arm_lst_nil"
  | list{_} => "arm_lst_one"
  | list{a, b, ..._} if a == b => "arm_lst_pair"
  | _ => "arm_lst_many"
  }

let str = s =>
  switch s {
  | "a" => "arm_str_a"
  | "b" => "arm_str_b"
  | _ => "arm_str_default"
  }

let tup = (a, b) =>
  switch (a, b) {
  | (true, true) => "arm_tup_tt"
  | (true, false) => "arm_tup_tf"
  | (false, _) => "arm_tup_f"
  }

let ifChain = (a, b) =>
  if a {
    "arm_if_a"
  } else if b {
    "arm_if_b"
  } else {
    "arm_if_c"
  }

let ifTernary = flag => {
  let chosen = if flag {
    "arm_ternary_t"
  } else {
    "arm_ternary_f"
  }
  chosen
}

let varReturn = (v, fallback) =>
  switch v {
  | Some(x) => x
  | None => fallback
  }

let orPattern = s =>
  switch s {
  | Empty | Unknown => "arm_or_none"
  | Circle(_) => "arm_or_circle"
  | Rect(_, _) | Square(_) => "arm_or_box"
  }

let imperativeSwitch = s => {
  let acc = ref(0.0)
  switch s {
  | Circle(r) => acc := acc.contents +. r
  | Rect(w, h) => acc := acc.contents +. w *. h
  | Square(x) => acc := acc.contents +. x *. x
  | Empty => acc := 0.0
  | Unknown => acc := -1.0
  }
  acc.contents
}

let multilineSwitch = s =>
  switch s {
  | Empty =>
    let msg = "arm_ml_empty"
    msg
  | Circle(r) =>
    let v = Float.toString(r)
    "arm_ml_circle:" ++ v
  | Rect(w, h) =>
    let a = w *. h
    Float.toString(a)
  | Square(x) =>
    let a = x *. x
    Float.toString(a)
  | Unknown =>
    let msg = "arm_ml_unknown"
    msg
  }

let lstRef = (l: list<int>, out: ref<int>) => {
  switch l {
  | list{} => out := 0
  | list{x} => out := x
  | list{x, y} => out := x + y
  | list{_, _, ..._} => out := 99
  }
  out.contents
}

let lstRefPair = (l: list<int>, out: ref<int>) => {
  switch l {
  | list{} => out := 100
  | list{x} => out := x + 100
  | list{x, y} => out := x + y + 100
  | list{_, _, ..._} => out := 199
  }
  out.contents
}

let guardRaiseIf = (c, fallbackVal) =>
  if c {
    throw(Not_found)
  } else {
    fallbackVal
  }

let guardRaiseSwitch = (accu, l) =>
  switch l {
  | list{} => accu
  | list{_, ..._} => throw(Not_found)
  }

let guardRaisePair = (accu, l1, l2) =>
  switch (l1, l2) {
  | (list{}, list{}) => accu
  | (list{a1, ..._}, list{a2, ..._}) => a1 + a2
  | (_, _) => throw(Not_found)
  }

type payloadOr =
  | PA(int)
  | PB(int)
  | PC

let orPatternPayload = x =>
  switch x {
  | PA(n) | PB(n) => n
  | PC => 42
  }

exception OrExnA(int, int)
exception OrExnB((int, int))

let tryOrPatternPayload = f =>
  try f() catch {
  | OrExnA(x, _)
  | OrExnB(x, _) => x
  | _ => 43
  }

type rec tree =
  | Leaf
  | Branch(tree, int, tree)

let sharedFieldReturn = (defaultVal, t) =>
  switch t {
  | Leaf => defaultVal
  | Branch(Leaf, nodeVal, _) => nodeVal
  | Branch(Branch(_, innerVal, _), nodeVal, _) => nodeVal + innerVal
  }

let collapsedDuplicateArm = x =>
  switch x {
  | PA(32) => 44
  | PA(_) => 44
  | PB(_) => 45
  | PC => 46
  }

let tailAnd = (a, b) => a > 0 && b > 0

let tailOr = (a, b) => a > 0 || b > 0

let tailAndMulti = (a, b) => a > 10 && b > 20

let tailOrMulti = (a, b) => a > 10 || b > 30

let reorderedPolyVar = x =>
  switch x {
  | #C => 202
  | #B => 201
  | #A => 200
  }
