let reads = 0;

export const counter = {
  get value() {
    return ++reads;
  },
};

export function receiverTag() {
  return this === undefined;
}

export let send;

export function makeUpdate(calls) {
  send = (n) => calls.push(`old:${n}`);
  return {
    get before() {
      send = (n) => calls.push(`new:${n}`);
      return 1;
    },
    after: 2,
  };
}
