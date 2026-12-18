// A take at the top level, then one in a function declared after it: the order says when the walk reaches a function's body.
const xs = [[1], [2], [3]];
const a = xs[$kava_take()](0);
function pop(q) {
  return q[$kava_take()](0);
}
console.log(`${a.length} ${pop(xs).length}`);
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
