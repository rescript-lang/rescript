// Both the tag and the @as keep their quotes in JavaScript
@tag("\\\"Kind\"")
type t = A({@as("\\\"Kind\"") x: int}) | B(int)
