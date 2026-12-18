'use strict';

let Primitive_int = require("./Primitive_int.cjs");
let Primitive_option = require("./Primitive_option.cjs");

function make(length, x) {
  if (length <= 0) {
    return [];
  }
  let arr = new Array(length);
  arr.fill(x);
  return arr;
}

function fromInitializer(length, f) {
  if (length <= 0) {
    return [];
  }
  let arr = new Array(length);
  for (let i = 0; i < length; ++i) {
    arr[i] = f(i);
  }
  return arr;
}

function isEmpty(arr) {
  return arr.length === 0;
}

function equal(a, b, eq) {
  let len = a.length;
  if (len === b.length) {
    let _i = 0;
    while (true) {
      let i = _i;
      if (i === len) {
        return true;
      }
      if (!eq(a[i], b[i])) {
        return false;
      }
      _i = i + 1 | 0;
      continue;
    };
  } else {
    return false;
  }
}

function compare(a, b, cmp) {
  let lenA = a.length;
  let lenB = b.length;
  if (lenA < lenB) {
    return -1;
  } else if (lenA > lenB) {
    return 1;
  } else {
    let _i = 0;
    while (true) {
      let i = _i;
      if (i === lenA) {
        return 0;
      }
      let c = cmp(a[i], b[i]);
      if (c !== 0) {
        return c;
      }
      _i = i + 1 | 0;
      continue;
    };
  }
}

function popChecked(array) {
  if (array.length !== 0) {
    return Primitive_option.some(array.pop());
  }
}

function shiftChecked(array) {
  if (array.length !== 0) {
    return Primitive_option.some(array.shift());
  }
}

function concatAll(arrays) {
  return [].concat(...arrays);
}

function indexOfOpt(arr, item) {
  let index = arr.indexOf(item);
  if (index !== -1) {
    return index;
  }
}

function lastIndexOfOpt(arr, item) {
  let index = arr.lastIndexOf(item);
  if (index !== -1) {
    return index;
  }
}

function elementAt(array, index) {
  if (index === -1) {
    return;
  } else {
    return Primitive_option.some(array[index]);
  }
}

function findChecked(array, f) {
  return elementAt(array, array.findIndex(f));
}

function findWithIndexChecked(array, f) {
  return elementAt(array, array.findIndex(f));
}

function findLastChecked(array, f) {
  return elementAt(array, array.findLastIndex(f));
}

function findLastWithIndexChecked(array, f) {
  return elementAt(array, array.findLastIndex(f));
}

function reduce(arr, init, f) {
  return arr.reduce(f, init);
}

function reduceWithIndex(arr, init, f) {
  return arr.reduce(f, init);
}

function reduceRight(arr, init, f) {
  return arr.reduceRight(f, init);
}

function reduceRightWithIndex(arr, init, f) {
  return arr.reduceRight(f, init);
}

function getChecked(array, index) {
  if (index >= 0 && index < array.length) {
    return Primitive_option.some(array[index]);
  }
}

function findIndexOpt(array, finder) {
  let index = array.findIndex(finder);
  if (index !== -1) {
    return index;
  }
}

function findLastIndexOpt(array, finder) {
  let index = array.findLastIndex(finder);
  if (index !== -1) {
    return index;
  }
}

function swapUnsafe(xs, i, j) {
  let tmp = xs[i];
  xs[i] = xs[j];
  xs[j] = tmp;
}

function random_int(min, max) {
  return (Math.floor(Math.random() * (max - min | 0)) | 0) + min | 0;
}

function shuffle(xs) {
  let len = xs.length;
  for (let i = 0; i < len; ++i) {
    swapUnsafe(xs, i, random_int(i, len));
  }
}

function toShuffled(xs) {
  let result = xs.slice();
  shuffle(result);
  return result;
}

function filterMap(a, f) {
  let l = a.length;
  let r = new Array(l);
  let j = 0;
  for (let i = 0; i < l; ++i) {
    let v = a[i];
    let v$1 = f(v);
    if (v$1 !== undefined) {
      r[j] = Primitive_option.valFromOption(v$1);
      j = j + 1 | 0;
    }
  }
  r.length = j;
  return r;
}

function keepSome(__x) {
  return filterMap(__x, x => x);
}

function filterMapWithIndex(a, f) {
  let l = a.length;
  let r = new Array(l);
  let j = 0;
  for (let i = 0; i < l; ++i) {
    let v = a[i];
    let v$1 = f(v, i);
    if (v$1 !== undefined) {
      r[j] = Primitive_option.valFromOption(v$1);
      j = j + 1 | 0;
    }
  }
  r.length = j;
  return r;
}

function findMap(arr, f) {
  let _i = 0;
  while (true) {
    let i = _i;
    if (i === arr.length) {
      return;
    }
    let r = f(arr[i]);
    if (r !== undefined) {
      return r;
    }
    _i = i + 1 | 0;
    continue;
  };
}

function zip(xs, ys) {
  let lenx = xs.length;
  let leny = ys.length;
  let len = Primitive_int.min(lenx, leny);
  let s = new Array(len);
  for (let i = 0; i < len; ++i) {
    s[i] = [
      xs[i],
      ys[i]
    ];
  }
  return s;
}

function zipBy(xs, ys, f) {
  let lenx = xs.length;
  let leny = ys.length;
  let len = Primitive_int.min(lenx, leny);
  let s = new Array(len);
  for (let i = 0; i < len; ++i) {
    s[i] = f(xs[i], ys[i]);
  }
  return s;
}

function partition(a, f) {
  let l = a.length;
  let i = 0;
  let j = 0;
  let a1 = new Array(l);
  let a2 = new Array(l);
  for (let ii = 0; ii < l; ++ii) {
    let v = a[ii];
    if (f(v)) {
      a1[i] = v;
      i = i + 1 | 0;
    } else {
      a2[j] = v;
      j = j + 1 | 0;
    }
  }
  a1.length = i;
  a2.length = j;
  return [
    a1,
    a2
  ];
}

function unzip(a) {
  let l = a.length;
  let a1 = new Array(l);
  let a2 = new Array(l);
  for (let i = 0; i < l; ++i) {
    let match = a[i];
    a1[i] = match[0];
    a2[i] = match[1];
  }
  return [
    a1,
    a2
  ];
}

function atChecked(array, index) {
  let length = array.length;
  let index$1 = index < 0 ? index + length | 0 : index;
  if (index$1 >= 0 && index$1 < length) {
    return Primitive_option.some(array[index$1]);
  }
}

function last(a) {
  let index = a.length - 1 | 0;
  if (index >= 0) {
    return Primitive_option.some(a[index]);
  }
}

exports.make = make;
exports.fromInitializer = fromInitializer;
exports.equal = equal;
exports.compare = compare;
exports.isEmpty = isEmpty;
exports.popChecked = popChecked;
exports.shiftChecked = shiftChecked;
exports.concatAll = concatAll;
exports.indexOfOpt = indexOfOpt;
exports.lastIndexOfOpt = lastIndexOfOpt;
exports.findChecked = findChecked;
exports.findWithIndexChecked = findWithIndexChecked;
exports.findLastChecked = findLastChecked;
exports.findLastWithIndexChecked = findLastWithIndexChecked;
exports.reduce = reduce;
exports.reduceWithIndex = reduceWithIndex;
exports.reduceRight = reduceRight;
exports.reduceRightWithIndex = reduceRightWithIndex;
exports.getChecked = getChecked;
exports.findIndexOpt = findIndexOpt;
exports.findLastIndexOpt = findLastIndexOpt;
exports.filterMap = filterMap;
exports.filterMapWithIndex = filterMapWithIndex;
exports.keepSome = keepSome;
exports.toShuffled = toShuffled;
exports.shuffle = shuffle;
exports.findMap = findMap;
exports.zip = zip;
exports.zipBy = zipBy;
exports.partition = partition;
exports.unzip = unzip;
exports.atChecked = atChecked;
exports.last = last;
/* No side effect */
