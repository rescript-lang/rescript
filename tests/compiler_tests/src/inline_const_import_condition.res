// The library's constant decides which branch is kept, so the library is
// imported, even though the use in the other branch is dropped.
let value = if Inline_const_import_lib.flag {
  0
} else {
  Inline_const_import_lib.int
}
