%%raw("1 +; 2")

let escaped = %raw(`\`x\` + "\${y}" +; 2`)

let continued = %raw(`1 \
  +; 2`)

external json: @as(json`[1,;]`) _ => unit = "json"

let separated = %raw(`1 +  2 +; 2`)
