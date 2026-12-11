// Spans: `px[row + x]` for x in from..to, read and stored, as a raster's
// span fill walks a row. Inside the buffer the loop is tested once before
// it; a store span that runs past the end pushes, as JavaScript's does; a
// `break` leaves the loop and a `continue` skips a pixel; an empty span
// writes nothing.
function blend(px, row, from, to, add) {
  for (let x = from; x < to; (x = $kava_i64(x + 1, "`++`", "array-span.kava, line 7, column 36"), x - 1)) {
    const d = $kava_item(px, ($kava_i64(row + x, "`+`", "array-span.kava, line 8, column 27")), "`[]`", "array-span.kava, line 8, column 22"); if (!($kava_is_i32(d))) $kava_fail("kava: type d: i32 failed (array-span.kava, line 8)");
    if (add === 1) {
      $kava_slot(px, ($kava_i64(row + x, "`+`", "array-span.kava, line 10, column 14")), "`[]`", "array-span.kava, line 10, column 9").item = $kava_i32(d + 1, "`+`", "array-span.kava, line 10, column 23");
    } else {
      $kava_slot(px, ($kava_i64(row + x, "`+`", "array-span.kava, line 12, column 14")), "`[]`", "array-span.kava, line 12, column 9").item = $kava_i32(d * 2, "`*`", "array-span.kava, line 12, column 23");
    }
  }
  { const result = $kava_item(px, ($kava_i64(row + from, "`+`", "array-span.kava, line 15, column 17")), "`[]`", "array-span.kava, line 15, column 12"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (array-span.kava, line 6)"); return result; }
}
function fill(px, row, from, to, v) {
  for (let x = from; x < to; (x = $kava_i64(x + 1, "`++`", "array-span.kava, line 18, column 36"), x - 1)) $kava_slot(px, ($kava_i64(row + x, "`+`", "array-span.kava, line 18, column 47")), "`[]`", "array-span.kava, line 18, column 42").item = v;
  { const result = px.length; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (array-span.kava, line 17)"); return result; }
}
function first_over(px, from, to, limit) {
  let found = -1; if (!($kava_is_i64(found))) $kava_fail("kava: type found: i64 failed (array-span.kava, line 22)");
  for (let x = from; x < to; (x = $kava_i64(x + 1, "`++`", "array-span.kava, line 23, column 36"), x - 1)) {
    if ($kava_item(px, (x), "`[]`", "array-span.kava, line 24, column 11") === 0) continue;
    if ($kava_item(px, (x), "`[]`", "array-span.kava, line 25, column 11") > limit) {
      found = x;
      break;
    }
  }
  { const result = found; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (array-span.kava, line 21)"); return result; }
}
const px = [1, 2, 3, 4, 5, 6]; if (!((Array.isArray(px) && px.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type px: i32[] failed (array-span.kava, line 32)");
console.log(blend(px, 3, 0, 3, 1), blend(px, 0, 1, 3, 0));
console.log($kava_item(px, (0), "`[]`", "array-span.kava, line 34, column 15"), $kava_item(px, (1), "`[]`", "array-span.kava, line 34, column 22"), $kava_item(px, (2), "`[]`", "array-span.kava, line 34, column 29"), $kava_item(px, (3), "`[]`", "array-span.kava, line 34, column 36"), $kava_item(px, (4), "`[]`", "array-span.kava, line 34, column 43"), $kava_item(px, (5), "`[]`", "array-span.kava, line 34, column 50"));
console.log(fill(px, 3, 1, 3, 9), fill(px, 4, 1, 4, 7), fill(px, 0, 2, 2, 8));
console.log($kava_item(px, (0), "`[]`", "array-span.kava, line 36, column 15"), $kava_item(px, (1), "`[]`", "array-span.kava, line 36, column 22"), $kava_item(px, (2), "`[]`", "array-span.kava, line 36, column 29"), $kava_item(px, (3), "`[]`", "array-span.kava, line 36, column 36"), $kava_item(px, (4), "`[]`", "array-span.kava, line 36, column 43"), $kava_item(px, (5), "`[]`", "array-span.kava, line 36, column 50"), $kava_item(px, (6), "`[]`", "array-span.kava, line 36, column 57"), $kava_item(px, (7), "`[]`", "array-span.kava, line 36, column 64"));
const zs = [0, 4, 0, 12, 30]; if (!((Array.isArray(zs) && zs.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type zs: i32[] failed (array-span.kava, line 37)");
console.log(first_over(zs, 0, 5, 10), first_over(zs, 0, 5, 50), first_over(zs, 4, 5, 10));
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
