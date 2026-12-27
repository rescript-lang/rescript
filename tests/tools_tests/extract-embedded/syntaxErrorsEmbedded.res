let invalidEscape = %sql(`select \xZZ`)
let string = %sql("select 1")
let template = %sql(`select 2`)
let other = %graphql(`query`)
