let f = x => x + 1

let f = _ => Console.log("test")

let f = () => Console.log("unit")

// pattern
let f = (Reducer(inst, comp)) => inst.render(comp)
let f = (Instance) => ()
let f = (a, b) => a + b
let f = (1, 2) => ()
let f = ("stringPattern") => ()
let f = ("stringPattern", "stringPattern") => ()
let f = (()) => ()
let f = ((a: int), (b: int)) => a + b
let f = (_, _) => ()
let f = ([a, b], [c, d]) => a + b  + c + d
let f = ({a}) => a + 1
let f = ({a, b}, {c, d}) => a + b + c + d
// let f = ((a,)) => a + 1
let f = ((a, b)) => a + b
let f = ((a, b), (c, d)) => a + b + c + d
let f = (exception Terminate) => ()
let f = (exception Terminate, exception Exit) => ()
let f = (list{}) => ()
let f = (list{x, ...xs}) => x + xs->Belt.List.length

// constrained pattern
let f = (x: int, y: int) => x + y

// ~labelName
let f = (~a, ~b) => a + b

// ~labelName as pattern
let f = (~a as x, ~b as y) => x + y

// ~ labelName as pattern : type
let f = (~a as x : int , ~b as y : int) => x + y

// ~ labelName = expr
let f = (~a=1, ~b=2, c) => a + b + c

// ~ labelName as pattern = expr
let f = (~a as x=1, ~b as y=2, c) => x + y + c

// ~ labelName as pattern : type = expr
let f = (~a as x: int=1, ~b as y: int=2, c) => x + y + c

// ~ labelName = ?
let f = (~a=?, ~b=?, c) => switch (a, b) {
| (Some(a), Some(b)) => a + b + c
| _ => 3
}

// ~ labelName as pattern = ?
let f = (~a as x=?, ~b as y=?, c) => switch (x, y) {
| (Some(a), Some(b)) => a + b + c
| _ => 3
}

// ~ labelName as pattern : type = ?
let f = (~a as x : option<int>=?, ~b as y : option<int>=?, c) => switch (x, y) {
| (Some(a), Some(b)) => a + b + c
| _ => 3
}

// trailing comma
let f = (a, b,) => a + b

let f = () => ()
let f = (()) => ()
let f = (a, b, c) => ()
let f = (a, b, c, d) => ()
let f = (a, b, c) => ()
let f = (@attr ~a, b, @attr ~c, d) => ()
let f = (@attr ~a, @attrOnB b, @attr ~c, @attrOnD d) => ()

let f = list => list()

switch colour {
| Red
  // don't pick this up as es6 arrow
  when l == l' || (Clflags.classic.contents && (l == Nolabel && !is_optional(l'))) => (t1, t2)
| _ => ()
}

let arr = [_ => doThings(), _ => doThings(), _ => doThings()]
let list = list{_ => doThings(), _ => doThings(), _ => doThings()}
let tuple = (_ => doThings(), _ => doThings(), _ => doThings())

_ => doThings()

let x = Constructore(_ => copyChecklistItemCB(), _ => copyChecklistItemCB())
let y = #Constructore(_ => copyChecklistItemCB(), _ => copyChecklistItemCB())

let f = (list) => list + 1

let foo = ((): unit)

type u = unit
let un = (():u)

type d<'a,'b> = ('a,'b)
let c = (): d<'a,'b> => (1,2)

let arr = (): array<nullable<int>> => []

let fn = f => f;
type f = int => unit;
let a = fn(_ => (): f);

let returnsArrayOption = (): option<array<string>> => Some(["foo"])

let constrainedTuple = ((1, 2): (int, int))
let constrainedUnitQualified = ((): M.t)
let constrainedUnitTuple = ((): (int, int))
let constrainedUnitTypeVar = ((): 'a)
let arrowReturnTuple = (x): (int, int) => (x, x)
let arrowReturnObj = (x): {"a": int} => {"a": x}
let arrowReturnFn = (x): (int => int) => y => x + y
let constrainedInArray = [(1, 2): (int, int)]
let constrainedInList = list{(1, 2): (int, int)}
let constrainedCoerced = ((1, 2): t :> u)
let constrainedPartialCall = foo((1, 2): (int, int)...)
module UnpackLowerWith = unpack((x): s with type t = int)
let unpackUpperBeforeBlock = () => {
  module M = unpack((x): S)
  {
    foo()
  }
}

// not an arrow: `with` on the next line continues the module type
module UnpackLowerWithNextLine = unpack((x): s
  with type t = int)
