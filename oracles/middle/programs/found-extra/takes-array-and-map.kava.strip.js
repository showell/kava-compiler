// A take from an owned array and one from an owned Map, in source order.
const xs = [[1], [2], [3]];
const a = xs[$kava_take()](2);
const m = new Map([["k", [4]]]);
const b = m[$kava_take()]("k");
console.log(`${a.length} ${b.length} ${xs.length}`);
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
