- Decode the escapes in the names of polymorphic variants, so that `#"a\nb"` is
  the string `"a\nb"`. Two spellings of a name, such as `#A` and `#"\u0041"`, or
  `#Foo` and `#\"Foo"`, are one polymorphic variant. Write a backslash that
  belongs to a name as `\\`: `#"C:\dir"` used to be the string `C:\dir`, and needs
  to be `#"C:\\dir"`. The same goes for names that a PPX generates. The text of a
  quoted identifier is still taken literally: `#\"a\nb"` is `#"a\\nb"`.
