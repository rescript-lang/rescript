// empty dict
let x = dict{}

// empty dict with inside comment
let x = dict{
  // inside comment

}

// one value
let x = dict{"foo": "bar"}

// two values
let x = dict{"foo": "bar", "bar": "baz"}

let baz = "foo"
let x = dict{"foo": "bar", "bar": "baz", "baz": baz}

// multiline
let x = dict{
	"foo": "bar",
	"bar": "baz",
	"baz": baz
}

// comments
let x = dict{/* foo */ "foo": "bar"}
let x = dict{"foo": /* foo */ "bar"}
let x = dict{"foo": "bar" /* foo */ }

let x = dict{
	// foo
	"foo": "bar",
	// bar
	"bar": "baz",
	// baz
	"baz": baz
}

let x = dict{
	"foo": "bar", // foo
	"bar": "baz", // bar
	"baz": baz // baz
}

let x = dict{
	"foo": /* foo */ "bar",
	"bar": /* bar */ "baz",
	"baz": /* bar */ baz
}

let x = dict{
	/* foo */ "foo": "bar",
	/* bar */ "bar": "baz",
	/* bar */ "baz": baz
}

let x = dict{
	"foo": "bar" /* foo */,
	"bar": "baz" /* bar */,
	"baz": baz /* bar */
}

let foo = dict{"a": 1}
let qux = dict{"c": 3}

let x = dict{...foo, "bar": 2, ...qux}

let x = dict{
  "before": 1,
  ...foo,
  "after": 2,
}

// runs of rows before, between and after spreads
let x = dict{
  "a": 1,
  "b": 2,
  ...foo,
  "c": 3,
  "d": 4,
  "e": 5,
  ...qux,
  "f": 6,
  "g": {
    let g = 7
    g
  },
}

let x = dict{"aaaaaaaaaaaaaaaa": 1, "bbbbbbbbbbbbbbbbbbbbbb": 2, ...foo, "cccccccccccccccc": 3, "dddddd": 4}

let x = dict{
  /* before foo */ ...foo,
  /* before bar */ "bar": 2,
  /* before baz */ ...qux,
}

let x = dict{
  ...foo /* after foo */,
  "bar": 2,
  ...qux /* after qux */,
}

// Attributes on a dict literal are kept
let x = @attr dict{"a": 1}
let x = @attr dict{...foo, "bar": 2}
let x = (@attr dict{"a": 1})->f

// A dict spread into a dict stays a spread
let x = dict{...dict{"a": 1}}
let x = dict{"a": 1, ...dict{"b": 2}}

// Keys keep the spelling of their escapes
let x = dict{"a\nb": 1, "\"q\"": 2, "\u0041": 3, "\\": 4, "é": 5}
let x = dict{...foo, "a\tb": 1}
let x = dict{"a\nb"}
