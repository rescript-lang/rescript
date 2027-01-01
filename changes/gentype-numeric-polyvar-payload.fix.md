- Fix the genType types of numeric polymorphic variants in the type of a value,
  when some of the cases have a payload. `[#1 | #2(int)]` became
  `"1" | { NAME: "2"; VAL: number }`, but the values are `1` and
  `{NAME: 2, VAL: ...}`.
