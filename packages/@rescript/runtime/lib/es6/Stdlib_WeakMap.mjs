

import * as Primitive_option from "./Primitive_option.mjs";

function getChecked(map, key) {
  if (map.has(key)) {
    return Primitive_option.some(map.get(key));
  }
}

export {
  getChecked,
}
/* No side effect */
