- List a functor application in `rescript-tools doc` as a `module` with its
  members and the argument's types, instead of a `moduleAlias` without items.
  This changes the docs JSON for every applied module, and fixes its `id`
  inside a nested module.
