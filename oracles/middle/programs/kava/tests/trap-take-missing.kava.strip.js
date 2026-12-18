// A typed Map's `take` of a key it doesn't hold traps in checked mode, as
// `get`'s does (trap-missing.kava): a typed Map holds no `undefined`.
const m = new Map();
let a = [1];
m.set("a", a);
const row = m[$kava_take()]("b");
console.log(row.join(","));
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
