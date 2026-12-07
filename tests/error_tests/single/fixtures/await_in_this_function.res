type receiver = {name: string}

let m =
  @this (self: receiver, x: promise<int>) => {
    let v = await x
    self.name ++ Int.toString(v)
  }
