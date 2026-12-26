address["street"] = "Brusselsestraat"
address["street"] = newYork->getExpensiveStreet

let () = @attr address["street"] = "Brusselsestraat"
let () = node["left"] = value->process->node["right"] = value->process
let () = (node["left"] = value->process)->node["right"] = value->process

let f = (o, v) => (o["x"] = v)["y"]

// The spelling of a name is kept
let () = o["\u0041"]["\"q\""] = 1
