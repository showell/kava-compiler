// A frame store sunk from a variable declared before its loop
// (x86/roc/Sinking.roc): `side` is assigned on every step of the inner loop
// but read only where the cell at `right` is a tree, and never after the
// loop, so its store and chain sink onto the tree's way as a `const` does.
// x86/remarks.shale holds its `sinking` remark, the sink's proof.
function count_squares(cells, width) {
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (sinking-after.kava, line 7)");
  const cell_count = cells.length; if (!($kava_is_i64(cell_count))) $kava_fail("kava: type cell_count: i64 failed (sinking-after.kava, line 8)");
  for (let i = 0; i < cell_count; (i = $kava_i64(i + 1, "`++`", "sinking-after.kava, line 9, column 41"), i - 1)) {
    if ($kava_item(cells, (i), "`[]`", "sinking-after.kava, line 10, column 14")) {
      const row = $kava_div_i64(i, width, "`divTrunc`", "sinking-after.kava, line 11, column 24"); if (!($kava_is_i64(row))) $kava_fail("kava: type row: i64 failed (sinking-after.kava, line 11)");
      const left = $kava_rem_i64(i , width, "`%`", "sinking-after.kava, line 12, column 27"); if (!($kava_is_i64(left))) $kava_fail("kava: type left: i64 failed (sinking-after.kava, line 12)");
      let side = 0; if (!($kava_is_i64(side))) $kava_fail("kava: type side: i64 failed (sinking-after.kava, line 13)");
      for (let right = $kava_i64(left + 1, "`+`", "sinking-after.kava, line 14, column 34"); right < width; (right = $kava_i64(right + 1, "`++`", "sinking-after.kava, line 14, column 59"), right - 1)) {
        side = $kava_i64(right - left, "`-`", "sinking-after.kava, line 15, column 22");
        if ($kava_item(cells, ($kava_i64($kava_i64(row * width, "`*`", "sinking-after.kava, line 16, column 23") + right, "`+`", "sinking-after.kava, line 16, column 31")), "`[]`", "sinking-after.kava, line 16, column 18")) {
          const bottom_left = $kava_i64($kava_i64(($kava_i64(row + side, "`+`", "sinking-after.kava, line 17, column 41")) * width, "`*`", "sinking-after.kava, line 17, column 49") + left, "`+`", "sinking-after.kava, line 17, column 57"); if (!($kava_is_i64(bottom_left))) $kava_fail("kava: type bottom_left: i64 failed (sinking-after.kava, line 17)");
          const bottom_right = $kava_i64(bottom_left + side, "`+`", "sinking-after.kava, line 18, column 49"); if (!($kava_is_i64(bottom_right))) $kava_fail("kava: type bottom_right: i64 failed (sinking-after.kava, line 18)");
          if (bottom_right < cells.length && $kava_item(cells, (bottom_left), "`[]`", "sinking-after.kava, line 19, column 51") && $kava_item(cells, (bottom_right), "`[]`", "sinking-after.kava, line 19, column 73")) (count = $kava_i64(count + 1, "`++`", "sinking-after.kava, line 19, column 94"), count - 1);
        }
      }
    }
  }
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (sinking-after.kava, line 6)"); return result; }
}

console.log(count_squares([true, true, true, true, true, true, true, true, true], 3));
console.log(count_squares([true, false, true, true, true, true, true, true, true], 3));
console.log(count_squares([true, true, true, true, true, true], 3));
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
