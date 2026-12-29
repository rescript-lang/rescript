type a = {foo: int}
type b = A({...a, @as("foo") x: int}) | B(int)

let v = A({foo: 1, x: 2})
