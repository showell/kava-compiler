// A take in a `for` loop's body: walked more than once, listed once.
function drain(m, n) {
  let got = 0;
  for (let i = 0; i < n; ++i) {
    got += m[$kava_take()](i).length;
  }
  return got;
}
console.log(`${drain(new Map([[0, [1]], [1, [2, 3]]]), 2)}`);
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
