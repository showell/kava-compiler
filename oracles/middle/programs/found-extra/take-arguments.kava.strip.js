// Two takes as one call's arguments, handed to `own` parameters: listed left to right.
function both(a, b) {
  return a.length + b.length;
}
const xs = [[1], [2]];
console.log(`${both(xs[$kava_take()](0), xs[$kava_take()](0))}`);
function $kava_take() {
  if ($kava_take.key === undefined) {
    const key = Symbol("kava take");
    const put = (proto, value) => Object.defineProperty(proto, key, { value });
    put(Map.prototype, function (k) {
      const v = this.get(k);
      this.delete(k);
      return v;
    });
    put(Array.prototype, function (i) { return this.splice(i, 1)[0]; });
    put(Object.prototype, function () {
      throw new Error("kava: `take` moves an item out of a Map or an Array");
    });
    $kava_take.key = key;
  }
  return $kava_take.key;
}
