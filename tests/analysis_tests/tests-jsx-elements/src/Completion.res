// Unrelated to the record of the same name that has the props
type attributes = {tWrong?: int}

// <div t
//       ^com

// <div testing={}
//               ^com

// <div size={}
//            ^com

let element = <div testing=true />
