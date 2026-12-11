// Arrays of objects of one shape: made empty and pushed to, a literal of
// them, read by index and walked, written in place, passed to functions and
// returned, nested in an object, and grown past their first room.
//
// Typed, an item read `ps[k]` of an array of records is refused until range
// proofs come, so `at` finds the item by a walk.
function point(x, y) {
  { const result = { x: x, y: y }; if (!(($kava_is_record(result, ["x", "y"]) && typeof result.x === "number" && typeof result.y === "number"))) $kava_fail("kava: type result: { x: number, y: number } failed (array-objects.kava, line 7)"); return result; }
}

function moved(p, d) {
  { const result = { x: p.x + d, y: p.y - d }; if (!(($kava_is_record(result, ["x", "y"]) && typeof result.x === "number" && typeof result.y === "number"))) $kava_fail("kava: type result: { x: number, y: number } failed (array-objects.kava, line 11)"); return result; }
}

function total(ps) {
  let s = 0; if (!(typeof s === "number")) $kava_fail("kava: type s: number failed (array-objects.kava, line 16)");
  for (const p of ps) s = s + p.x * 10 + p.y;
  { const result = s; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (array-objects.kava, line 15)"); return result; }
}

function shifted(ps, d) {
  const out = []; if (!((Array.isArray(out) && out.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["x", "y"]) && typeof $kava_item_1.x === "number" && typeof $kava_item_1.y === "number"))))) $kava_fail("kava: type out: { x: number, y: number }[] failed (array-objects.kava, line 22)");
  for (const p of ps) out.push(moved(p, d));
  { const result = out; if (!((Array.isArray(result) && result.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["x", "y"]) && typeof $kava_item_1.x === "number" && typeof $kava_item_1.y === "number"))))) $kava_fail("kava: type result: { x: number, y: number }[] failed (array-objects.kava, line 21)"); return result; }
}

function at(ps, k) {
  let i = 0; if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (array-objects.kava, line 28)");
  for (const p of ps) {
    if (i === k) { const result = p; if (!(($kava_is_record(result, ["x", "y"]) && typeof result.x === "number" && typeof result.y === "number"))) $kava_fail("kava: type result: { x: number, y: number } failed (array-objects.kava, line 27)"); return result; }
    (i = $kava_i64(i + 1, "`++`", "array-objects.kava, line 31, column 6"), i - 1);
  }
  { const result = { x: 0, y: 0 }; if (!(($kava_is_record(result, ["x", "y"]) && typeof result.x === "number" && typeof result.y === "number"))) $kava_fail("kava: type result: { x: number, y: number } failed (array-objects.kava, line 27)"); return result; }
}

const ps = []; if (!((Array.isArray(ps) && ps.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["x", "y"]) && typeof $kava_item_1.x === "number" && typeof $kava_item_1.y === "number"))))) $kava_fail("kava: type ps: { x: number, y: number }[] failed (array-objects.kava, line 36)");
for (let i = 0; i < 11; (i = $kava_i32(i + 1, "`++`", "array-objects.kava, line 37, column 31"), i - 1)) ps.push(point((i), ($kava_i32(i * i, "`*`", "array-objects.kava, line 37, column 73"))));
console.log(ps.length, at(ps, 0).x, at(ps, 10).y, total(ps));
$kava_slot(ps, (3), "`[]`", "array-objects.kava, line 39, column 3").item = point(-1, -2);
$kava_slot(ps, (ps.length), "`[]`", "array-objects.kava, line 40, column 3").item = point(100, 200);
console.log(ps.length, at(ps, 3).x, at(ps, 3).y, at(ps, 11).x, total(ps));
const qs = shifted(ps, 0.5); if (!((Array.isArray(qs) && qs.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["x", "y"]) && typeof $kava_item_1.x === "number" && typeof $kava_item_1.y === "number"))))) $kava_fail("kava: type qs: { x: number, y: number }[] failed (array-objects.kava, line 42)");
console.log(qs.length, at(qs, 11).x, at(qs, 11).y, total(qs));
const pair = [point(1, 2), point(3, 4)]; if (!((Array.isArray(pair) && pair.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["x", "y"]) && typeof $kava_item_1.x === "number" && typeof $kava_item_1.y === "number"))))) $kava_fail("kava: type pair: { x: number, y: number }[] failed (array-objects.kava, line 44)");
at(pair, 0).x = 9;
console.log(at(pair, 0).x, at(pair, 1).y, at(pair, 0) === at(pair, 1), at(pair, 0) === at(pair, 0));
const scene = { name: "s", points: pair, count: 2 }; if (!(($kava_is_record(scene, ["name", "points", "count"]) && typeof scene.name === "string" && (Array.isArray(scene.points) && scene.points.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["x", "y"]) && typeof $kava_item_1.x === "number" && typeof $kava_item_1.y === "number"))) && $kava_is_i32(scene.count)))) $kava_fail("kava: type scene: { name: string, points: { x: number, y: number }[], count: i32 } failed (array-objects.kava, line 47)");
scene.points.push(point(5, 6));
console.log(scene.points.length, at(scene.points, 2).y, pair.length);
let last = 0; if (!(typeof last === "number")) $kava_fail("kava: type last: number failed (array-objects.kava, line 50)");
for (const p of scene.points) {
  last = p.x;
}
console.log(last);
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
