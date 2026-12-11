type id<'entity> = {value: int}

let load = (_: id<string>) => ()

// A tag that no field uses still tells two ids apart without `:>`
let mix = (id: id<int>) => load(id)
