- A class type (`@instanceOf`) is accepted without `:>` for a class type it
  coerces to at function arguments, record fields (including JSX props), and
  constructor payloads, and for the elements of an array or tuple written
  there. Within another type, such as `array<_>` or the parameter of a
  callback, only declarations that state the same classes are accepted
  without `:>`.
