// Type aliases: `type Name = <type>;` at the top level, an alias exactly its
// definition (no new type, so `Point` and `{ x: number, y: number }` are
// one), named anywhere in the file, before its declaration too. Each alias
// is used here in every place a type is written: a parameter, a result, a
// `let` and a `const`, a record's field, an array's items and another
// alias's definition.
function moved(p, by) {
  { const result = { x: p.x + by.dx, y: p.y + by.dy }; if (!(($kava_is_record(result, ["x", "y"]) && typeof result.x === "number" && typeof result.y === "number"))) $kava_fail("kava: type result: Point failed (aliases.kava, line 7)"); return result; }
}







function walk(start, steps) {
  const out = [start]; if (!((Array.isArray(out) && out.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["x", "y"]) && typeof $kava_item_1.x === "number" && typeof $kava_item_1.y === "number"))))) $kava_fail("kava: type out: Path failed (aliases.kava, line 18)");
  let here = start; if (!(($kava_is_record(here, ["x", "y"]) && typeof here.x === "number" && typeof here.y === "number"))) $kava_fail("kava: type here: Point failed (aliases.kava, line 19)");
  for (const step of steps) {
    here = moved(here, step);
    out.push(here);
  }
  { const result = out; if (!((Array.isArray(result) && result.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["x", "y"]) && typeof $kava_item_1.x === "number" && typeof $kava_item_1.y === "number"))))) $kava_fail("kava: type result: Path failed (aliases.kava, line 17)"); return result; }
}

function span(path) {
  let first = { x: 0, y: 0 }; if (!(($kava_is_record(first, ["x", "y"]) && typeof first.x === "number" && typeof first.y === "number"))) $kava_fail("kava: type first: { x: number, y: number } failed (aliases.kava, line 28)");
  let last = first; if (!(($kava_is_record(last, ["x", "y"]) && typeof last.x === "number" && typeof last.y === "number"))) $kava_fail("kava: type last: Point failed (aliases.kava, line 29)");
  let seen = 0; if (!($kava_is_i32(seen))) $kava_fail("kava: type seen: Count failed (aliases.kava, line 30)");
  for (const p of path) {
    if (seen === 0) first = p;
    last = p;
    (seen = $kava_i32(seen + 1, "`++`", "aliases.kava, line 34, column 9"), seen - 1);
  }
  { const result = { from: first, to: last }; if (!(($kava_is_record(result, ["from", "to"]) && ($kava_is_record(result.from, ["x", "y"]) && typeof result.from.x === "number" && typeof result.from.y === "number") && ($kava_is_record(result.to, ["x", "y"]) && typeof result.to.x === "number" && typeof result.to.y === "number")))) $kava_fail("kava: type result: Segment failed (aliases.kava, line 27)"); return result; }
}

function counted(path) {
  let n = 0; if (!($kava_is_i32(n))) $kava_fail("kava: type n: Count failed (aliases.kava, line 40)");
  for (const p of path) (n = $kava_i32(n + 1, "`++`", "aliases.kava, line 41, column 26"), n - 1);
  { const result = n; if (!($kava_is_i32(result))) $kava_fail("kava: type result: Count failed (aliases.kava, line 39)"); return result; }
}

const steps = [{ dx: 1, dy: 0 }, { dx: 0, dy: 2 }, { dx: -3, dy: 1 }]; if (!((Array.isArray(steps) && steps.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["dx", "dy"]) && typeof $kava_item_1.dx === "number" && typeof $kava_item_1.dy === "number"))))) $kava_fail("kava: type steps: Step[] failed (aliases.kava, line 45)");
const path = walk({ x: 0, y: 0 }, steps); if (!((Array.isArray(path) && path.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["x", "y"]) && typeof $kava_item_1.x === "number" && typeof $kava_item_1.y === "number"))))) $kava_fail("kava: type path: Path failed (aliases.kava, line 46)");
const whole = span(path); if (!(($kava_is_record(whole, ["from", "to"]) && ($kava_is_record(whole.from, ["x", "y"]) && typeof whole.from.x === "number" && typeof whole.from.y === "number") && ($kava_is_record(whole.to, ["x", "y"]) && typeof whole.to.x === "number" && typeof whole.to.y === "number")))) $kava_fail("kava: type whole: Segment failed (aliases.kava, line 47)");
console.log(path.length, whole.from.x, whole.from.y, whole.to.x, whole.to.y, counted(path));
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
