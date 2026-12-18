// expect-takes' near miss: an `expect` that reads a Map in place, then a take outside it, and an owned string read by an `expect` and appended.
const m = new Map([["a", [1]]]);
let s = "x";


s += "y";
const row = m[$kava_take()]("a");
console.log(`${row.length} ${s}`);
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
