let add = (a, b) => a + b
let getOne = async () => 1

// add(_, x) is a function of its own, which isn't async
let addOne = async () => add(_, await getOne())
