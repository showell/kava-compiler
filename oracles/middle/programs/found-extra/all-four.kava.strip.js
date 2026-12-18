// Every kind of item in one program: a move, appends of both forms, and a take with its call.
let s = "a";
s = s + "b";
s += "c";
const xs = [[1], [2]];
const row = xs[$kava_take()](1);
const t = s;
console.log(`${t} ${row.length}`);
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
