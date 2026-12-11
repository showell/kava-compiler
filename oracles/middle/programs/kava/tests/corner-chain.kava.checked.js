// A chain of sums a length compare ends, squares' corner block, whose
// range tests move to the compare's cold way (x86/roc/TypedLowering.roc,
// `chain_moved`): the sums that pass and both ways of the compare
// (trap-corner-negative.kava holds a negative sum).
function corner(cells, width, row, left, side) {
  const bottom_left = $kava_i64($kava_i64(($kava_i64(row + side, "`+`", "corner-chain.kava, line 6, column 33")) * width, "`*`", "corner-chain.kava, line 6, column 41") + left, "`+`", "corner-chain.kava, line 6, column 49"); if (!($kava_is_i64(bottom_left))) $kava_fail("kava: type bottom_left: i64 failed (corner-chain.kava, line 6)");
  const bottom_right = $kava_i64(bottom_left + side, "`+`", "corner-chain.kava, line 7, column 41"); if (!($kava_is_i64(bottom_right))) $kava_fail("kava: type bottom_right: i64 failed (corner-chain.kava, line 7)");
  if (bottom_right < cells.length && $kava_item(cells, (bottom_left), "`[]`", "corner-chain.kava, line 8, column 43") && $kava_item(cells, (bottom_right), "`[]`", "corner-chain.kava, line 8, column 65")) { const result = 1; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (corner-chain.kava, line 5)"); return result; }
  { const result = 0; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (corner-chain.kava, line 5)"); return result; }
}
function below(xs, n, w, a, b) {
  const s = $kava_i64($kava_i64(n * w, "`*`", "corner-chain.kava, line 12, column 20") + a, "`+`", "corner-chain.kava, line 12, column 24"); if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (corner-chain.kava, line 12)");
  const t = $kava_i64(s + b, "`+`", "corner-chain.kava, line 13, column 20"); if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (corner-chain.kava, line 13)");
  if (t < xs.length) { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (corner-chain.kava, line 11)"); return result; }
  { const result = -1; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (corner-chain.kava, line 11)"); return result; }
}
function squares(cells, width) {
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (corner-chain.kava, line 18)");
  for (let i = 0; i < cells.length; (i = $kava_i64(i + 1, "`++`", "corner-chain.kava, line 19, column 43"), i - 1)) {
    if ($kava_item(cells, (i), "`[]`", "corner-chain.kava, line 20, column 14")) {
      const row = $kava_div_i64(i, width, "`divTrunc`", "corner-chain.kava, line 21, column 24"); if (!($kava_is_i64(row))) $kava_fail("kava: type row: i64 failed (corner-chain.kava, line 21)");
      const left = $kava_rem_i64(i , width, "`%`", "corner-chain.kava, line 22, column 27"); if (!($kava_is_i64(left))) $kava_fail("kava: type left: i64 failed (corner-chain.kava, line 22)");
      for (let right = $kava_i64(left + 1, "`+`", "corner-chain.kava, line 23, column 34"); right < width; (right = $kava_i64(right + 1, "`++`", "corner-chain.kava, line 23, column 59"), right - 1)) {
        const side = $kava_i64(right - left, "`-`", "corner-chain.kava, line 24, column 33"); if (!($kava_is_i64(side))) $kava_fail("kava: type side: i64 failed (corner-chain.kava, line 24)");
        if ($kava_item(cells, ($kava_i64($kava_i64(row * width, "`*`", "corner-chain.kava, line 25, column 23") + right, "`+`", "corner-chain.kava, line 25, column 31")), "`[]`", "corner-chain.kava, line 25, column 18")) {
          const bottom_left = $kava_i64($kava_i64(($kava_i64(row + side, "`+`", "corner-chain.kava, line 26, column 41")) * width, "`*`", "corner-chain.kava, line 26, column 49") + left, "`+`", "corner-chain.kava, line 26, column 57"); if (!($kava_is_i64(bottom_left))) $kava_fail("kava: type bottom_left: i64 failed (corner-chain.kava, line 26)");
          const bottom_right = $kava_i64(bottom_left + side, "`+`", "corner-chain.kava, line 27, column 49"); if (!($kava_is_i64(bottom_right))) $kava_fail("kava: type bottom_right: i64 failed (corner-chain.kava, line 27)");
          if (bottom_right < cells.length && $kava_item(cells, (bottom_left), "`[]`", "corner-chain.kava, line 28, column 51") && $kava_item(cells, (bottom_right), "`[]`", "corner-chain.kava, line 28, column 73")) (count = $kava_i64(count + 1, "`++`", "corner-chain.kava, line 28, column 94"), count - 1);
        }
      }
    }
  }
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (corner-chain.kava, line 17)"); return result; }
}
const map = [true, true, true, true, true, true, true, true, true]; if (!((Array.isArray(map) && map.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type map: boolean[] failed (corner-chain.kava, line 35)");
console.log(corner(map, 3, 0, 0, 1));
console.log(corner(map, 3, 1, 1, 1));
console.log(corner(map, 3, 1, 0, 2));
console.log(below(map, 2, 3, 2, 1));
console.log(below(map, 0, 3, 0, 0));
console.log(below(map, 3, 3, 0, 0));
console.log(squares(map, 3));
console.log(squares([true, true, true, true, true, true], 3));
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
