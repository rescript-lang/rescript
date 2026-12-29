let regex = String.replaceRegExp("ab", /ab/g, "c")
//                                      ^hov

let raw: int => int = %raw(`x => x + 1`)
//                             ^hov

let ffi = String.length("a") + %ffi(`(a, b) => a + b`)(1, 2)
//                                     ^hov

let todo = (): string => %todo("later")
//                         ^hov
