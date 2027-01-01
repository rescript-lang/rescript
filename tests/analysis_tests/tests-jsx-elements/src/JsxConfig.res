// The settings of rescript.json apply before the first `@@jsxConfig`
// <div t
//       ^com

module Inner = {
  // The module's default host elements, not those of rescript.json
  @@jsxConfig({module_: "OtherJsx"})

  // <div t
  //       ^com

  // <div> {"a"->string} </div>
  //                   ^com

  @@jsxConfig({elements: "OtherDom"})

  // <div t
  //       ^com

  // <div testOther={} />
  //                 ^com

  let element = <div testOther=true />
}

// Those of the module don't apply after it
// <div t
//       ^com

@@jsxConfig({module_: "OtherJsx", elements: "OtherDom"})

// <div t
//       ^com

// The type of the argument comes from the prop of the file's library
// <div onPress={press => press} />
//                          ^hov

// <div onPress={press => switch press { | Short => () | _ => () }} />
//                                                       ^xfm

// An invalid escape in the attribute doesn't stop completion
// @@jsxConfig({module_: `\u`, e})
//                              ^com
