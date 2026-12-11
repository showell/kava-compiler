// An `i64[]` laid out as words (ItemLayouts' `Words64`, where LaidOut.roc
// keeps the layout): literals, empty and not, read and stored at an index
// (inside, and at the length, which pushes), pushed past the record's room
// so its items move, its length, walked by `for ... of` and by a counted
// loop, passed to a function typed so and returned from one, and items at
// 2^53's edges and negative, which a word holds as it is. The arrays are
// `main`'s locals: a top-level `const` is a cell once the program has
// functions, which LaidOut keeps boxed.
function filled(n) {
  const out = []; if (!((Array.isArray(out) && out.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type out: i64[] failed (words.kava, line 10)");
  for (let i = 0; i < n; (i = $kava_i64(i + 1, "`++`", "words.kava, line 11, column 32"), i - 1)) out.push($kava_i64($kava_i64(i * i, "`*`", "words.kava, line 11, column 47") - 7, "`-`", "words.kava, line 11, column 51"));
  { const result = out; if (!((Array.isArray(result) && result.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type result: i64[] failed (words.kava, line 9)"); return result; }
}
function total(xs) {
  let sum = 0; if (!($kava_is_i64(sum))) $kava_fail("kava: type sum: i64 failed (words.kava, line 15)");
  for (const x of xs) sum = $kava_i64(sum + x, "`+`", "words.kava, line 16, column 33");
  { const result = sum; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (words.kava, line 14)"); return result; }
}
function swapEnds(xs) {
  const last = $kava_i64(xs.length - 1, "`-`", "words.kava, line 20, column 31"); if (!($kava_is_i64(last))) $kava_fail("kava: type last: i64 failed (words.kava, line 20)");
  const first = $kava_item(xs, (0), "`[]`", "words.kava, line 21, column 24"); if (!($kava_is_i64(first))) $kava_fail("kava: type first: i64 failed (words.kava, line 21)");
  $kava_slot(xs, (0), "`[]`", "words.kava, line 22, column 5").item = $kava_item(xs, (last), "`[]`", "words.kava, line 22, column 13");
  $kava_slot(xs, (last), "`[]`", "words.kava, line 23, column 5").item = first;
}
function main() {
  const edges = [9007199254740991, -9007199254740991, 0, -1]; if (!((Array.isArray(edges) && edges.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type edges: i64[] failed (words.kava, line 26)");
  console.log($kava_item(edges, (0), "`[]`", "words.kava, line 27, column 20"), $kava_item(edges, (1), "`[]`", "words.kava, line 27, column 30"), $kava_item(edges, (2), "`[]`", "words.kava, line 27, column 40"), $kava_item(edges, (3), "`[]`", "words.kava, line 27, column 50"), edges.length);
  const grown = filled(40); if (!((Array.isArray(grown) && grown.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type grown: i64[] failed (words.kava, line 28)");
  console.log(grown.length, $kava_item(grown, (0), "`[]`", "words.kava, line 29, column 34"), $kava_item(grown, (39), "`[]`", "words.kava, line 29, column 44"), total(grown));
  swapEnds(grown);
  console.log($kava_item(grown, (0), "`[]`", "words.kava, line 31, column 20"), $kava_item(grown, (39), "`[]`", "words.kava, line 31, column 30"));
  $kava_slot(grown, (40), "`[]`", "words.kava, line 32, column 8").item = 5;
  console.log(grown.length, $kava_item(grown, (40), "`[]`", "words.kava, line 33, column 34"));
  let counted = 0; if (!($kava_is_i64(counted))) $kava_fail("kava: type counted: i64 failed (words.kava, line 34)");
  for (let i = 0; i < grown.length; (i = $kava_i64(i + 1, "`++`", "words.kava, line 35, column 43"), i - 1)) counted = $kava_i64(counted + $kava_rem_i64($kava_item(grown, (i), "`[]`", "words.kava, line 35, column 72") , 7, "`%`", "words.kava, line 35, column 76"), "`+`", "words.kava, line 35, column 65");
  console.log(counted);
  const small = [3, -4]; if (!((Array.isArray(small) && small.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type small: i64[] failed (words.kava, line 37)");
  $kava_slot(small, (1), "`[]`", "words.kava, line 38, column 8").item = $kava_i64($kava_item(small, (0), "`[]`", "words.kava, line 38, column 19") * 10, "`*`", "words.kava, line 38, column 23");
  small.push(-2);
  console.log($kava_item(small, (0), "`[]`", "words.kava, line 40, column 20"), $kava_item(small, (1), "`[]`", "words.kava, line 40, column 30"), $kava_item(small, (2), "`[]`", "words.kava, line 40, column 40"), small.length, total(small));
}
main();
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
