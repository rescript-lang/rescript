'use strict';


function createWithNull() {
  return Object.create(null);
}

function createWithNullAndProperties(properties) {
  return Object.create(null, properties);
}

function copy(object) {
  return Object.assign({}, object);
}

exports.createWithNull = createWithNull;
exports.createWithNullAndProperties = createWithNullAndProperties;
exports.copy = copy;
/* No side effect */
