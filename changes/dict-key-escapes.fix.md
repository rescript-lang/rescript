- Decode the escapes in the keys of dict literals and patterns, so that
  `dict{"a\nb": 1}` has the key that `Dict.get("a\nb")` reads, and
  `dict{"\"q\"": 1}` no longer gets the key `q\`. Write a backslash that
  belongs to a key as `\\`: `dict{"C:\dir": 1}` used to have the key `C:\dir`,
  and needs to be `dict{"C:\\dir": 1}`.
