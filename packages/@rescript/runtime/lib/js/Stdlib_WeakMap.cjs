'use strict';

let Primitive_option = require("./Primitive_option.cjs");

function getChecked(map, key) {
  if (map.has(key)) {
    return Primitive_option.some(map.get(key));
  }
}

exports.getChecked = getChecked;
/* No side effect */
