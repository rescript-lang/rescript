let rec count = n =>
  if n <= 0 {
    0
  } else {
    1 + (@tailcall count(n - 1))
  }

@val external cleanup: unit => unit = "cleanup"

let rec withCleanup = n =>
  if n <= 0 {
    0
  } else {
    try {
      @tailcall
      withCleanup(n - 1)
    } finally {
      cleanup()
    }
  }

let rec even = n =>
  if n <= 0 {
    true
  } else {
    @tailcall
    odd(n - 1)
  }
and odd = n => n > 0 && even(n - 1)

let rec suppressed = n =>
  if n <= 0 {
    0
  } else {
    1 + (@warning("-51") @tailcall suppressed(n - 1))
  }
