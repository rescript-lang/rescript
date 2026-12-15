'use strict';

let Primitive_option = require("./Primitive_option.cjs");

function $$delete$1(dict, string) {
  delete(dict[string]);
}

let forEach = ((dict, f) => {
  for (var i in dict) {
    f(dict[i]);
  }
});

let forEachWithKey = ((dict, f) => {
  for (var i in dict) {
    f(dict[i], i);
  }
});

let mapValues = ((dict, f) => {
  var target = {}, i;
  for (i in dict) {
    target[i] = f(dict[i]);
  }
  return target;
});

let size = ((dict) => {
  var size = 0, i;
  for (i in dict) {
    size++;
  }
  return size;
});

let isEmpty = ((dict) => {
  for (var _ in dict) {
    return false
  }
  return true
});

function getChecked(dict, key) {
  if (key in dict) {
    return Primitive_option.some(dict[key]);
  }
}

exports.getChecked = getChecked;
exports.$$delete = $$delete$1;
exports.size = size;
exports.isEmpty = isEmpty;
exports.forEach = forEach;
exports.forEachWithKey = forEachWithKey;
exports.mapValues = mapValues;
/* No side effect */
