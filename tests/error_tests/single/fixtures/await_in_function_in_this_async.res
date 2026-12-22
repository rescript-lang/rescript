type receiver = {name: string}

let m = @this async (_self: receiver) => (y: promise<int>) => await y
