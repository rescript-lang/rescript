let f = (o: {"a\nb": int, "\"q\"": int}) => o["a\nb"]
let x = f({"\"q\"": 1})
