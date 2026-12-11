// kava/lib/hash.kava: the seeded hash, a scene's source of repeatable
// randomness: Math.imul written out, lowbias32's mixing constants and the
// golden-ratio seed step.

// Math.imul, written out: an i32 `*` traps past its range, so the 16-bit
// halves are multiplied in numbers (each product and sum exact below 2^53)
// and wrapped by `wrapI32`.
function imul(a, b) {
	const au = (a >>> 0); if (!(typeof au === "number")) $kava_fail("kava: type au: number failed (hash.kava, line 9)");
	const bu = (b >>> 0); if (!(typeof bu === "number")) $kava_fail("kava: type bu: number failed (hash.kava, line 10)");
	const ahi = Math.floor(au / 65536); if (!(typeof ahi === "number")) $kava_fail("kava: type ahi: number failed (hash.kava, line 11)");
	const alo = au - ahi * 65536; if (!(typeof alo === "number")) $kava_fail("kava: type alo: number failed (hash.kava, line 12)");
	const bhi = Math.floor(bu / 65536); if (!(typeof bhi === "number")) $kava_fail("kava: type bhi: number failed (hash.kava, line 13)");
	const blo = bu - bhi * 65536; if (!(typeof blo === "number")) $kava_fail("kava: type blo: number failed (hash.kava, line 14)");
	{ const result = $kava_wrap_i32((ahi * blo + alo * bhi) * 65536 + alo * blo); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (hash.kava, line 8)"); return result; }
}

const MIX_FIRST = 0x7feb352d; if (!($kava_is_i32(MIX_FIRST))) $kava_fail("kava: type MIX_FIRST: i32 failed (hash.kava, line 18)");
const MIX_SECOND = $kava_wrap_i32(0x846ca68b); if (!($kava_is_i32(MIX_SECOND))) $kava_fail("kava: type MIX_SECOND: i32 failed (hash.kava, line 19)");
const SEED_GOLDEN = $kava_wrap_i32(0x9e3779b1); if (!($kava_is_i32(SEED_GOLDEN))) $kava_fail("kava: type SEED_GOLDEN: i32 failed (hash.kava, line 20)");

// A 32-bit integer hash (lowbias32), the seeded PRNG: [0, 1).
function mix32(x) {
	let h = x; if (!($kava_is_i32(h))) $kava_fail("kava: type h: i32 failed (hash.kava, line 24)");
	h = h ^ $kava_to_i32(h >>> 16, "hash.kava, line 25, column 10");
	h = imul(h, MIX_FIRST);
	h = h ^ $kava_to_i32(h >>> 15, "hash.kava, line 27, column 10");
	h = imul(h, MIX_SECOND);
	h = h ^ $kava_to_i32(h >>> 16, "hash.kava, line 29, column 10");
	{ const result = (h >>> 0) / 4294967296; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (hash.kava, line 23)"); return result; }
}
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
