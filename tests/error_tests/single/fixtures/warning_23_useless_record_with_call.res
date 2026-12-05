type t = {a: int, b: int}

let make = () => {a: 1, b: 2}
let r2 = {...make(), a: 3, b: 4}

let _ = r2
