// A typed Map's entries walked by `for...of`, each name typed by the Map's
// (`[key, row]` of a Map<string, number[]> is a string and a number[]), the
// same by `entries()`, and `take`, which moves a value out as `get` then
// `delete` does.
const shelves = new Map();
let a = [1, 2];
let b = [3, 4, 5];
shelves.set("a", a);
shelves.set("bb", b);
let total = 0;
for (const [key, row] of shelves) total += row.length + key.length;
let widest = 0;
for (const [key, row] of shelves.entries()) {
  const width = key.length * row.length;
  if (width > widest) widest = width;
}
const taken = shelves[$kava_take()]("a");
console.log(`${total} ${widest} ${taken.join(",")} ${shelves.has("a")} ${shelves.size}`);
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
