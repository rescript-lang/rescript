


function createWithNull() {
  return Object.create(null);
}

function createWithNullAndProperties(properties) {
  return Object.create(null, properties);
}

function copy(object) {
  return Object.assign({}, object);
}

export {
  createWithNull,
  createWithNullAndProperties,
  copy,
}
/* No side effect */
