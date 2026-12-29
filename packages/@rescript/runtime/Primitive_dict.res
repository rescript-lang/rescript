// Only for PPXes that use the v0 AST: it encodes dict literals as calls of these
// functions (see compiler/ast0/ast_dict0.ml). The compiler itself doesn't use
// this module. It can go once v0 PPXes are no longer supported.

// The argument must be an array literal of pairs with string literal keys
external make: array<(string, 'a)> => dict<'a> = "%makedict"

@variadic @val external spread: (dict<'a>, array<dict<'a>>) => dict<'a> = "Object.assign"
