let simple = {"a": 1, "b": true}

let nested = {"x": {"y": {"z": 3}}, "s": "hello"}

let read = nested["x"]["y"]

let write = (o: {.."a": int}) => o["a"] = 2

let inAcall = Console.log({"tag": "point", "value": 1})

let escaped = {"a\nb": 1, "\"q\"": 2, "\u0041": 3}

let readEscaped = escaped["\u0041"] + escaped["\"q\""]

let writeEscaped = (o: {@set "a\nb": int, "\"q\"": int}) => o["a\nb"] = 2
