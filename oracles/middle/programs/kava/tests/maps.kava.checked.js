// Typed Maps and Sets (LANGUAGE.md, "Maps and Sets"): keys, values and
// items held to their types, `get` the value type, and the walks typed.
// The bank port's accounts by name motivated them (kava/tests/bank/).


function total(accounts) {
  let sum = 0; if (!($kava_is_i64(sum))) $kava_fail("kava: type sum: i64 failed (maps.kava, line 7)");
  for (const name of accounts.keys()) sum = $kava_i64(sum + ( $kava_held(accounts.get(name), "`get`", "maps.kava, line 8, column 55").balance), "`+=`", "maps.kava, line 8, column 43");
  { const result = sum; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (maps.kava, line 6)"); return result; }
}

function counted(words) {
  const counts = new Map(); if (!((counts instanceof Map && Array.from(counts).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && $kava_is_i32($kava_value_1))))) $kava_fail("kava: type counts: Map<string, i32> failed (maps.kava, line 13)");
  for (const w of words) {
    if (counts.has(w)) counts.set(w, $kava_i32($kava_held(counts.get(w), "`get`", "maps.kava, line 15, column 45") + 1, "`+`", "maps.kava, line 15, column 52"));
    else counts.set(w, 1);
  }
  { const result = counts; if (!((result instanceof Map && Array.from(result).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && $kava_is_i32($kava_value_1))))) $kava_fail("kava: type result: Map<string, i32> failed (maps.kava, line 12)"); return result; }
}

function distinct(ids) {
  const seen = new Set(); if (!((seen instanceof Set && Array.from(seen).every(($kava_member_1) => $kava_is_i64($kava_member_1))))) $kava_fail("kava: type seen: Set<i64> failed (maps.kava, line 22)");
  for (const id of ids) seen.add(id);
  let sum = 0; if (!($kava_is_i64(sum))) $kava_fail("kava: type sum: i64 failed (maps.kava, line 24)");
  for (const id of seen) sum = $kava_i64(sum + ( id), "`+=`", "maps.kava, line 25, column 30");
  { const result = $kava_i64(sum + seen.size, "`+`", "maps.kava, line 26, column 14"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (maps.kava, line 21)"); return result; }
}

const accounts = new Map(); if (!((accounts instanceof Map && Array.from(accounts).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && ($kava_is_record($kava_value_1, ["balance"]) && $kava_is_i64($kava_value_1.balance)))))) $kava_fail("kava: type accounts: Map<string, Account> failed (maps.kava, line 29)");
accounts.set("ada", { balance: 70 });
accounts.set("alan", { balance: 35 });
$kava_held(accounts.get("ada"), "`get`", "maps.kava, line 32, column 10").balance = $kava_i64(accounts.get("ada").balance + ( 5), "`+=`", "maps.kava, line 32, column 29");
const counts = counted(["a", "b", "a"]); if (!((counts instanceof Map && Array.from(counts).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && $kava_is_i32($kava_value_1))))) $kava_fail("kava: type counts: Map<string, i32> failed (maps.kava, line 33)");
let most = 0; if (!($kava_is_i32(most))) $kava_fail("kava: type most: i32 failed (maps.kava, line 34)");
for (const n of counts.values()) if (n > most) most = n;
console.log(total(accounts), $kava_held(counts.get("a"), "`get`", "maps.kava, line 36, column 37"), counts.size, most, distinct([4, 4, 7]), accounts.delete("alan"), accounts.has("alan"));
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
