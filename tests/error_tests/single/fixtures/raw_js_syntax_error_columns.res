%%raw("1 +; 2")

let escaped = %raw(`\`x\` + "\${y}" +; 2`)

let continued = %raw(`1 \
  +; 2`)

let separated = %raw(`1 +  2 +; 2`)
