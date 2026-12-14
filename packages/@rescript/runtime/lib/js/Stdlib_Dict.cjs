'use strict';


function $$delete$1(dict, string) {
  delete(dict[string]);
}

function concat(dict1, dict2) {
  return Object.assign({}, dict1, dict2);
}

function concatMany(target, sources) {
  return Object.assign({}, target, ...sources);
}

function concatAll(dictionaries) {
  return Object.assign({}, ...dictionaries);
}

function copy(dictionary) {
  return Object.assign({}, dictionary);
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

exports.$$delete = $$delete$1;
exports.size = size;
exports.isEmpty = isEmpty;
exports.concat = concat;
exports.concatMany = concatMany;
exports.concatAll = concatAll;
exports.copy = copy;
exports.forEach = forEach;
exports.forEachWithKey = forEachWithKey;
exports.mapValues = mapValues;
/* No side effect */
