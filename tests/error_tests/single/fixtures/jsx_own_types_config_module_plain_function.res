@@jsxConfig({version: 4, module_: "Mini"})

module Mini = {
  type element
  type component<'props>
  external component: ('props => element) => component<'props> = "%component_identity"
  @val external null: element = "null"
}

let x: Mini.component<{"index": int}> = _ => Mini.null
