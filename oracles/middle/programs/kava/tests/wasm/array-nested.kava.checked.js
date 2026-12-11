// Arrays of arrays: a grid built row by row, a literal of rows, read and
// written two deep, walked by nested `for ... of`, and an array of objects
// that hold arrays of objects.
//
// Typed, an item read `g[k]` of an array of arrays or records is refused
// until range proofs come, so `row` and `tree` find the item by a walk.
function grid(rows, cols) {
  const g = []; if (!((Array.isArray(g) && g.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => $kava_is_i32($kava_item_2))))))) $kava_fail("kava: type g: i32[][] failed (array-nested.kava, line 8)");
  for (let r = 0; r < rows; (r = $kava_i32(r + 1, "`++`", "array-nested.kava, line 9, column 35"), r - 1)) {
    const row = []; if (!((Array.isArray(row) && row.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type row: i32[] failed (array-nested.kava, line 10)");
    for (let c = 0; c < cols; (c = $kava_i32(c + 1, "`++`", "array-nested.kava, line 11, column 37"), c - 1)) row.push($kava_i32($kava_i32(r * cols, "`*`", "array-nested.kava, line 11, column 52") + c, "`+`", "array-nested.kava, line 11, column 59"));
    g.push(row);
  }
  { const result = g; if (!((Array.isArray(result) && result.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => $kava_is_i32($kava_item_2))))))) $kava_fail("kava: type result: i32[][] failed (array-nested.kava, line 7)"); return result; }
}

function row(g, k) {
  let i = 0; if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (array-nested.kava, line 18)");
  for (const r of g) {
    if (i === k) { const result = r; if (!((Array.isArray(result) && result.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type result: i32[] failed (array-nested.kava, line 17)"); return result; }
    (i = $kava_i64(i + 1, "`++`", "array-nested.kava, line 21, column 6"), i - 1);
  }
  { const result = []; if (!((Array.isArray(result) && result.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type result: i32[] failed (array-nested.kava, line 17)"); return result; }
}

function words(g, k) {
  let i = 0; if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (array-nested.kava, line 27)");
  for (const r of g) {
    if (i === k) { const result = r; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type result: string[] failed (array-nested.kava, line 26)"); return result; }
    (i = $kava_i64(i + 1, "`++`", "array-nested.kava, line 30, column 6"), i - 1);
  }
  { const result = []; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type result: string[] failed (array-nested.kava, line 26)"); return result; }
}

function tree(ts, k) {
  let i = 0; if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (array-nested.kava, line 36)");
  for (const t of ts) {
    if (i === k) { const result = t; if (!(($kava_is_record(result, ["id", "kids"]) && $kava_is_i32(result.id) && (Array.isArray(result.kids) && result.kids.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["id"]) && $kava_is_i32($kava_item_1.id))))))) $kava_fail("kava: type result: { id: i32, kids: { id: i32 }[] } failed (array-nested.kava, line 35)"); return result; }
    (i = $kava_i64(i + 1, "`++`", "array-nested.kava, line 39, column 6"), i - 1);
  }
  { const result = { id: 0, kids: [] }; if (!(($kava_is_record(result, ["id", "kids"]) && $kava_is_i32(result.id) && (Array.isArray(result.kids) && result.kids.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["id"]) && $kava_is_i32($kava_item_1.id))))))) $kava_fail("kava: type result: { id: i32, kids: { id: i32 }[] } failed (array-nested.kava, line 35)"); return result; }
}

function kid(ks, k) {
  let i = 0; if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (array-nested.kava, line 45)");
  for (const t of ks) {
    if (i === k) { const result = t; if (!(($kava_is_record(result, ["id"]) && $kava_is_i32(result.id)))) $kava_fail("kava: type result: { id: i32 } failed (array-nested.kava, line 44)"); return result; }
    (i = $kava_i64(i + 1, "`++`", "array-nested.kava, line 48, column 6"), i - 1);
  }
  { const result = { id: 0 }; if (!(($kava_is_record(result, ["id"]) && $kava_is_i32(result.id)))) $kava_fail("kava: type result: { id: i32 } failed (array-nested.kava, line 44)"); return result; }
}

const g = grid(4, 5); if (!((Array.isArray(g) && g.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => $kava_is_i32($kava_item_2))))))) $kava_fail("kava: type g: i32[][] failed (array-nested.kava, line 53)");
$kava_slot(row(g, 2), (3), "`[]`", "array-nested.kava, line 54, column 10").item = -1;
let s = 0; if (!($kava_is_i32(s))) $kava_fail("kava: type s: i32 failed (array-nested.kava, line 55)");
for (const r of g) {
  for (const x of r) s = $kava_i32(s + x, "`+`", "array-nested.kava, line 57, column 28");
}
console.log(g.length, row(g, 3).length, $kava_item(row(g, 2), (3), "`[]`", "array-nested.kava, line 59, column 50"), $kava_item(row(g, 3), (4), "`[]`", "array-nested.kava, line 59, column 64"), s);
const rows = [[1, 2], [3], []]; if (!((Array.isArray(rows) && rows.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => $kava_is_i32($kava_item_2))))))) $kava_fail("kava: type rows: i32[][] failed (array-nested.kava, line 60)");
row(rows, 2).push(4);
rows.push([5, 6, 7]);
console.log(rows.length, $kava_item(row(rows, 2), (0), "`[]`", "array-nested.kava, line 63, column 38"), $kava_item(row(rows, 3), (2), "`[]`", "array-nested.kava, line 63, column 55"));
const names = [["a", "b"], ["c"]]; if (!((Array.isArray(names) && names.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => typeof $kava_item_2 === "string")))))) $kava_fail("kava: type names: string[][] failed (array-nested.kava, line 64)");
words(names, 1).push("d");
console.log($kava_item(words(names, 1), (1), "`[]`", "array-nested.kava, line 66, column 28") + $kava_item(words(names, 0), (0), "`[]`", "array-nested.kava, line 66, column 49"));
const trees = []; if (!((Array.isArray(trees) && trees.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["id", "kids"]) && $kava_is_i32($kava_item_1.id) && (Array.isArray($kava_item_1.kids) && $kava_item_1.kids.every(($kava_item_2) => ($kava_is_record($kava_item_2, ["id"]) && $kava_is_i32($kava_item_2.id))))))))) $kava_fail("kava: type trees: { id: i32, kids: { id: i32 }[] }[] failed (array-nested.kava, line 67)");
for (let i = 0; i < 3; (i = $kava_i32(i + 1, "`++`", "array-nested.kava, line 68, column 30"), i - 1)) {
  const kids = []; if (!((Array.isArray(kids) && kids.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["id"]) && $kava_is_i32($kava_item_1.id)))))) $kava_fail("kava: type kids: { id: i32 }[] failed (array-nested.kava, line 69)");
  for (let k = 0; k <= i; (k = $kava_i32(k + 1, "`++`", "array-nested.kava, line 70, column 33"), k - 1)) kids.push({ id: $kava_i32($kava_i32(i * 10, "`*`", "array-nested.kava, line 70, column 55") + k, "`+`", "array-nested.kava, line 70, column 60") });
  trees.push({ id: i, kids: kids });
}
let ids = 0; if (!($kava_is_i32(ids))) $kava_fail("kava: type ids: i32 failed (array-nested.kava, line 73)");
for (const t of trees) {
  for (const k of t.kids) ids = $kava_i32($kava_i32(ids + k.id, "`+`", "array-nested.kava, line 75, column 37") + t.id, "`+`", "array-nested.kava, line 75, column 44");
}
console.log(trees.length, tree(trees, 2).kids.length, kid(tree(trees, 2).kids, 2).id, ids);
function $kava_fail(message) {
  throw new Error(message);
}
function $kava_is_i32(v) {
  return Number.isInteger(v) && v >= -2147483648 && v <= 2147483647
    && !Object.is(v, -0);
}
function $kava_is_i64(v) {
  return Number.isSafeInteger(v) && !Object.is(v, -0);
}
function $kava_is_record(v, keys) {
  return typeof v === "object" && v !== null && !Array.isArray(v)
    && Object.keys(v).length === keys.length
    && keys.every((k) => Object.prototype.hasOwnProperty.call(v, k));
}
function $kava_poison(message) {
  const fail = () => $kava_fail(message);
  return new Proxy({}, {
    get: fail, set: fail, has: fail, deleteProperty: fail, ownKeys: fail,
    getOwnPropertyDescriptor: fail, defineProperty: fail, getPrototypeOf: fail,
  });
}
function $kava_live(v) {
  if (v !== null && v !== undefined) { v["$kava live"]; }
  return v;
}
function $kava_lend(v, message) {
  if (v === null || (typeof v !== "object" && typeof v !== "function")) {
    return v;
  }
  const fail = () => $kava_fail(message);
  const collection = v instanceof Map || v instanceof Set;
  const writes = ["set", "add", "delete", "clear", $kava_take()];
  // A counted build calls a method by its site's key, a Symbol.
  const names = globalThis.$kava_key_names;
  const name_of = (key) => (names && names.has(key) ? names.get(key) : key);
  return new Proxy(v, {
    get(target, key) {
      const x = Reflect.get(target, key, target);
      if (collection && typeof x === "function") {
        if (writes.includes(name_of(key))) { return fail; }
        return (...args) => $kava_lend(x.apply(target, args), message);
      }
      return typeof x === "function" ? x : $kava_lend(x, message);
    },
    set: fail, defineProperty: fail, deleteProperty: fail, setPrototypeOf: fail,
  });
}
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
function $kava_trap(said, place) {
  process.stderr.write("kava: " + said + " (" + place + ")\n");
  process.exit(1);
}
function $kava_i32(v, what, place) {
  if (v >= -2147483648 && v <= 2147483647) return v + 0;
  $kava_trap("i32 overflow: " + what, place);
}
function $kava_i64(v, what, place) {
  if (v >= -9007199254740991 && v <= 9007199254740991) return v + 0;
  $kava_trap("i64 overflow: " + what, place);
}
function $kava_rem_i32(a, b, what, place) {
  if (b === 0) $kava_trap("i32 remainder by zero: " + what, place);
  return a % b + 0;
}
function $kava_rem_i64(a, b, what, place) {
  if (b === 0) $kava_trap("i64 remainder by zero: " + what, place);
  return a % b + 0;
}
function $kava_div_i32(a, b, what, place) {
  if (b === 0) $kava_trap("i32 division by zero: " + what, place);
  return $kava_i32(Math.trunc(a / b), what, place);
}
function $kava_floor_div_i32(a, b, what, place) {
  if (b === 0) $kava_trap("i32 division by zero: " + what, place);
  return $kava_i32(Math.floor(a / b), what, place);
}
function $kava_floor_div_i64(a, b, what, place) {
  if (b === 0) $kava_trap("i64 division by zero: " + what, place);
  return $kava_i64(Math.floor(a / b), what, place);
}
function $kava_pow(base, exponent, fits, named, what, place) {
  if (exponent < 0) {
    if (base === 1) return 1;
    if (base === -1) return exponent % 2 === 0 ? 1 : -1;
    $kava_trap(named + " power with a negative exponent: " + what, place);
  }
  let result = 1;
  while (exponent > 0) {
    if (exponent % 2 !== 0) result = fits(result * base, what, place);
    exponent = Math.trunc(exponent / 2);
    if (exponent > 0) base = fits(base * base, what, place);
  }
  return result + 0;
}
function $kava_pow_i32(a, b, what, place) {
  return $kava_pow(a, b, $kava_i32, "i32", what, place);
}
function $kava_pow_i64(a, b, what, place) {
  return $kava_pow(a, b, $kava_i64, "i64", what, place);
}
function $kava_wrap_i32(v) {
  return v | 0;
}
function $kava_div_i64(a, b, what, place) {
  if (b === 0) $kava_trap("i64 division by zero: " + what, place);
  return $kava_i64(Math.trunc(a / b), what, place);
}
function $kava_to_i32(v, place) {
  if (Number.isInteger(v) && v >= -2147483648 && v <= 2147483647) return v + 0;
  $kava_trap("toI32 of " + v + " traps: no i32 holds it", place);
}
function $kava_item(xs, i, what, place) {
  const inside = Number.isInteger(i) && i >= 0 && i < xs.length;
  if (inside) return xs[i];
  $kava_trap("item read outside the array: " + what, place);
}
function $kava_slot(xs, i, what, place) {
  return { set item(v) {
    if (Number.isInteger(i) && i >= 0 && i <= xs.length) { xs[i] = v; return; }
    $kava_trap("item stored outside the array: " + what, place);
  } };
}
function $kava_held(v, what, place) {
  if (v !== undefined) return v;
  $kava_trap(what.slice(1, -1) + " of a key the Map doesn't hold: " + what, place);
}
function $kava_to_i64(v, place) {
  if (Number.isSafeInteger(v)) return v + 0;
  $kava_trap("toI64 of " + v + " traps: no i64 holds it", place);
}
