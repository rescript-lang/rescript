- Decode the escapes in the names of object fields, in literals, accesses and
  types. `{"a\nb": 1}` has the property that JavaScript reads as `o["a\nb"]`,
  instead of one with a backslash and an `n`, and `{"\"q\"": 1}` no longer gets
  the property `q\`. Write a backslash that belongs to a name as `\\`: `{"C:\dir": 1}`
  used to have the property `C:\dir`, and needs to be `{"C:\\dir": 1}`. The same
  goes for names that a PPX generates. The text of a quoted identifier is still
  taken literally: `"a\\nb"` accesses the field of `{...o, "x": int, \"a\nb": int}`.
