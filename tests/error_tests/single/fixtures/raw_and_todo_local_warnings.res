// A local @warning reaches the warnings of %raw and %todo
@warning("-103")
let quietRaw = %raw(`1 +;`)

@warning("-110")
let quietTodo = () => %todo

let raw = %raw(`2 +;`)

let todo = () => %todo

@warning("-103")
%%raw("var = 1")
