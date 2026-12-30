- Add `@tailcall` on a call to check that it is lowered to a JavaScript
  self-recursion loop. If the compiler cannot verify this, it reports warning
  51. The decorator does not change code generation.
