- Inlined functions such as `Option.getOr` and `Option.map` no longer call
  `Primitive_option.valFromOption` on an argument whose payload cannot be `undefined`.
