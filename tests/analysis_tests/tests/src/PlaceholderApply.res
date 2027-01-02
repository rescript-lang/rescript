type item = {name: string, count: int}

let update = (prefix: string, item: item, ~count: int) => {...item, name: prefix, count}

// let f = update(_, {na})
//                     ^com

// let f = update(_, {name: "", count: 1}, ~co)
//                                            ^com

// let f = update(_, {name: "", count: 1}, ~count=1)
//                                 ^she

// let f = "a"->update({name: "", count: 1}, ~count=_)
//                                 ^she

let f = update(_, {name: "", count: 1}, ~count=2)
//  ^hov
