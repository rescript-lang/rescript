'use strict';

let Primitive_option = require("./Primitive_option.cjs");

function isEmpty(map) {
  return map.size === 0;
}

function getChecked(map, key) {
  if (map.has(key)) {
    return Primitive_option.some(map.get(key));
  }
}

exports.isEmpty = isEmpty;
exports.getChecked = getChecked;
/* No side effect */
