

import * as Primitive_option from "./Primitive_option.mjs";

function isEmpty(map) {
  return map.size === 0;
}

function getChecked(map, key) {
  if (map.has(key)) {
    return Primitive_option.some(map.get(key));
  }
}

export {
  isEmpty,
  getChecked,
}
/* No side effect */
