- Add `@tailcall` to check whether a call compiles to a JavaScript
  self-recursion loop. Warning 51 fires once if any copy remains an ordinary
  call. Calls eliminated by inlining are exempt.
