/* Copyright (C) 2015-2016 Bloomberg Finance L.P.
 * Copyright (C) 2017- Hongbo Zhang, Authors of ReScript
 *
 * SPDX-License-Identifier: MIT
 */

module Int = Stdlib_Int

external length: string => int = "%string_length"
@send external charCodeAt: (string, int) => int = "charCodeAt"

// Multiply int32 with C-style overflow behavior
external imul: (int, int) => int = "Math.imul"

let rotl32 = (x: int, n) => Int.bitwiseOr(Int.shiftLeft(x, n), Int.shiftRightUnsigned(x, 32 - n))

let hash_mix_int = (h, d) => {
  let d = ref(d)
  d.contents = imul(d.contents, 0xcc9e2d51)
  d.contents = rotl32(d.contents, 15)
  d.contents = imul(d.contents, 0x1b873593)
  let h = ref(Int.bitwiseXor(h, d.contents))
  h.contents = rotl32(h.contents, 13)
  h.contents + Int.shiftLeft(h.contents, 2) + 0xe6546b64
}

let hash_final_mix = h => {
  let h = ref(Int.bitwiseXor(h, Int.shiftRightUnsigned(h, 16)))
  h.contents = imul(h.contents, 0x85ebca6b)
  h.contents = Int.bitwiseXor(h.contents, Int.shiftRightUnsigned(h.contents, 13))
  h.contents = imul(h.contents, 0xc2b2ae35)
  Int.bitwiseXor(h.contents, Int.shiftRightUnsigned(h.contents, 16))
}

let hash_mix_string = (h, s) => {
  let len = length(s)
  let block = len / 4 - 1
  let hash = ref(h)
  for i in 0 to block {
    let j = 4 * i
    let w = Int.bitwiseOr(
      Int.bitwiseOr(
        Int.bitwiseOr(s->charCodeAt(j), Int.shiftLeft(s->charCodeAt(j + 1), 8)),
        Int.shiftLeft(s->charCodeAt(j + 2), 16),
      ),
      Int.shiftLeft(s->charCodeAt(j + 3), 24),
    )

    hash.contents = hash_mix_int(hash.contents, w)
  }
  let modulo = Int.bitwiseAnd(len, 0b11)
  if modulo != 0 {
    let w = if modulo == 3 {
      Int.bitwiseOr(
        Int.bitwiseOr(
          Int.shiftLeft(s->charCodeAt(len - 1), 16),
          Int.shiftLeft(s->charCodeAt(len - 2), 8),
        ),
        s->charCodeAt(len - 3),
      )
    } else if modulo == 2 {
      Int.bitwiseOr(Int.shiftLeft(s->charCodeAt(len - 1), 8), s->charCodeAt(len - 2))
    } else {
      s->charCodeAt(len - 1)
    }

    hash.contents = hash_mix_int(hash.contents, w)
  }
  hash.contents = Int.bitwiseXor(hash.contents, len)
  hash.contents
}
