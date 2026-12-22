let greetUser = async (userId) => {
  let name = await getUserName(userId)  
  "Hello " ++ name ++ "!"
}

async () => 123

let fetch = {
    async (url) => browserFetch(url)
}

let fetch2 = {
    async (url) => browserFetch(url)
    async (url) => browserFetch2(url)
}

// don't parse async es6 arrow
let async = {
    let f = async()
    ()->async
    async()
    async.async

    {async: async[async]}

    result->async->mapAsync(a => doStuff(a))
}

let f = isPositive ? (async (a, b) : int => a + b) : async (c, d) : int => c - d

let foo = async(~a=34)
let bar = async(~a)=>a+1

let ex1 = await 3 + await 4
let ex2 = await 3 ** await 4
let ex3 = await foo->bar(~arg)
let ex4 = await foo.bar.baz


let attr1 = @a async x => x+1
let attr2 =  @a async (type a) => (type b c, x) => 3
let attr3 =  @a  (type a) => async (type b c, x) => 3
let attr4 =  @a  (type a) => @b async (type b c, x) => 3
let attr5 : int =  @a @b async (type a, type b c) => (x:a) => x

// A guard calling a function named async is a call, not an async arrow
let guarded = v =>
  switch v {
  | Some(x) if async(x) => async () => x
  | _ => async () => 0
  }

// Outside guards, async arrows parse wherever expressions do
let scrutinee = switch async () => 1 {
| _ => 0
}

// A parenthesized guard is not an arrow either
let parenthesizedGuard = v =>
  switch v {
  | Some(x) if (x) => 1
  | _ => 0
  }

// Calls to a function named async inside a type constraint
let constrainedAsyncCall = (async(1): int)
let constrainedAsyncUnitCall = (async(): M.t)
let constrainedAsyncIndex = arr[async(1): int]
let constrainedAsyncDictSpread = dict{...async(1): dict<int>}
let constrainedAsyncCoerced = (async(1): int :> float)
module UnpackAsyncWith = unpack(async(1): s with type t = int)

// A parameter named async
let asyncParam = async => async + 1
let asyncParamInBraces = {async => async + 1}
let asyncModifierAndParam = async async => async + 1
let asyncModifierAndParamInBraces = {async async => async + 1}

// Async arrows with complex return types
let asyncReturnType = async (x): M.t<int> => x
let asyncReturnTuple = async (): (int, string) => (1, "a")
