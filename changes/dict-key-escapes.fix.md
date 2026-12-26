- Decode the escapes in the keys of dict literals and patterns, so that
  `dict{"a\nb": 1}` has the key that `Dict.get("a\nb")` reads, and
  `dict{"\"q\"": 1}` no longer gets the key `q\`.
