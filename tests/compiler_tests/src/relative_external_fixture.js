let reads = 0;

export const counter = {
  get value() {
    return ++reads;
  },
};

export function receiverTag() {
  return this === undefined;
}
