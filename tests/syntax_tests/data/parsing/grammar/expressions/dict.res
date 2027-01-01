// empty dict
let x = dict{}

// one value
let x = dict{"foo": "bar"}

// two values
let x = dict{"foo": "bar", "bar": "baz"}

let baz = "foo"
let x = dict{"foo": "bar", "bar": "baz", "baz": baz}

let foo = dict{"a": 1}
let qux = dict{"c": 3}
let x = dict{...foo, "bar": 2, ...qux}
let x = dict{"before": 1, ...foo, "after": 2}
let x = dict{...foo}

// a key is decoded like a string constant and keeps its spelling
let x = dict{"a\nb": 1, "\"q\"": 2, "\u0041": 3, "é": 4}
let x = dict{...foo, "a\tb": "a\tb"}

// the name of a punned entry is the spelling of its key
let x = dict{"a\nb"}
