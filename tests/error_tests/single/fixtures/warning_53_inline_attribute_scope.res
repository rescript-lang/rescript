// @warning on a binding covers the checks of its @inline attribute. Only
// `reported` is reported.
@warning("-53") @inline let silencedLet = Some(1)

@warning("-53") @inline
module SilencedModule = {
  let x = 1
}

@inline let reported = Some(1)
