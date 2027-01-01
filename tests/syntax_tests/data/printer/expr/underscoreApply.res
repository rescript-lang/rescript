let x = f(a, _, c)
let x = f(a, g(x, _, z), _)
let x = f(_, x, c)
let x = f(_, _, _)
let x = f(g(_))
let x = f(~a=1, ~b=_, ~c=2)
let x = f(~a=_, ~b=_, ~c=_)
let x = f(~a=_, ~b=_, ~c=g(~x=2, ~y=_, ~z=_))

let nested = x => List.length(_);
let nested2 = (x, y, z) => List.length(_);

let l = [1,2,3]->List.map (i => i+1, _)->List.filter (i => i>0, _);

let l = (i => i+1)->List.map(_, [1,2,3]);

let x = List.length(_);

let incr = (~v) => v+1;

let l1 = [1,2,3]->List.map(incr(~v=_))->List.length;

let l2 = [1,2,3]->List.map(incr(~v =_))->List.length;

let optParam = (~v=?, ()) => v == None ? 0 : 1;

let l1 =
 [Some(1), None, Some(2)]->List.map(optParam(~v=?_, ()))->List.length;

let l2 =
 [Some(1), None, Some(2)]->List.map(optParam(~v =?_, ()))->List.length;

// callback in last position
f(a, b, (a, b) => List.length(_))
// callback in first position
f((a, b) => List.length(_), a, b)

f(a, b, _)(x, y)
-f(a, b, _)
f(a, b, _) + g(x, _, z)
f(a, b, _) + g(x, _, z) + h(alpha, beta, _)

assert(f(a, b, _))

getDirector(a, b, _).name

f(a, b, _) ? g(x, y, _) : h(alpha, beta, _)

<div onClick=f(a, b, _) />
<div> {f(a, b, _)} </div>

f(a, b, _)[ix]
f(a, b, _)[ix] = 2

getDirector(a, b, _).name = "Steve"

filterNone->Array.get(_, 0)
filterNone->Array.get(_, 0)
Array.get(_, 0)
1 + Array.get(_, 0)
Array.get(_, 1) + Array.get(_, 0)
let f = Array.get(_, 0)

let photo = pricedRoom["room"]["photos"]->filterNone->Array.get(_, 0)

underscoreWithComments(
  // Comment 1
  x => {
    // Comment 2
    something()
  },
  _,
)

let status =
    json
    ->optional(field("status", string, _), _)
    ->Option.mapOr(Status.Active, Status.fromString)

a->map2(_, fn)

a->map2(fn)

a->f(_, _, b)

// partial application
let x = f(_, 1, ...)
let x = a->f(_, 1, ...)
let x = a->f(b, _, ...)

// in a pipe, only a redundant first _ can go
let x = a->f(_, b)
let x = a->f(_, _, b)
let x = a->f(~l=_, b)
let x = a->f(_)
let x = a->f(~l=_)
let x = a->f(/* c */ _, b)

// without the _, the call of an operator would be printed as an operation or
// be an invalid pipe
let x = a->\"->"(_, f)
let x = a->\"->"(_, f, b)
let x = a->\"~-"(_, b)
let x = a->not(_, b)
let x = a->\"+"(_, b, c)

// without the _, a would no longer be evaluated first
let x = a()->g()(_, b)
let x = a()->o.f(_, b)
let x = a()->f(_, ~l=b())
let x = a()->M.f(_, b())

// without the _, a lone () prints as f() and loses its comment or attribute
let x = a->f(_, ())
let x = a->f(_, /* c */ ())
let x = a->f(_, () /* c */)
let x = a->f(_, @attr ())

// functions written by hand stay functions
let x = __x => f(__x, 1)
let x = async __x => f(__x, 1)
let x = f(__x, _)

// attributes and operators
let x = (@attr f(_, 1))->g
let x = a->(@attr f(_, 1))
let x = 1 + (@attr f(_, 1))
let x = \"+"(_, 1)
let x = f(_, 1)(_, 2)
let x = (f(_, 1) :> t)

// comments
let x = /* a */ f(_, 1) /* b */
let x = f(_ /* a */, 1 /* b */)
