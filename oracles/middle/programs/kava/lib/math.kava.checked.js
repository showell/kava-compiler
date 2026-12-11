// KavaScript's own math: sin, cos, tan, atan2, exp and pow (with the log it
// needs), in typed KavaScript of numbers alone, so a scene computes the same
// digits under node (checked and strip modes) and compiled to wasm, which
// imports no math from its host (Steve, 2026-11-29). They need not match
// node's Math to the last digit: each is accurate to a few units in the
// last place over the ranges the demos use (a spike measured pow on [0, 1]
// to 5.4e-16 relative, and 4.6e-14 over x in [1e-6, 1e6] and y in [-20,
// 20], where y log x magnifies log's error).
//
// kava has no modules yet: a scene's build puts this text in front of the
// scene's own (canvas/campfire/kava_check.shale), and strip mode writes it
// as the classic script canvas/campfire/math.js that campfire.js runs
// beside (kava/README.md, "A stopgap library").
//
// Each function reduces its argument to a small range by an identity, then
// sums a polynomial: exp by powers of two (x - k ln 2), log by powers of
// two and 2 atanh(s), sin and cos by multiples of pi/2, tan as sin over cos,
// atan by 1/x and pi/6 steps, atan2 from atan by quadrant.

const MATH_LN2_HI = 0.6931471803691238; if (!(typeof MATH_LN2_HI === "number")) $kava_fail("kava: type MATH_LN2_HI: number failed (math.kava, line 20)");
const MATH_LN2_LO = 1.9082149292705877e-10; if (!(typeof MATH_LN2_LO === "number")) $kava_fail("kava: type MATH_LN2_LO: number failed (math.kava, line 21)");
const MATH_LN2 = 0.6931471805599453; if (!(typeof MATH_LN2 === "number")) $kava_fail("kava: type MATH_LN2: number failed (math.kava, line 22)");
const MATH_PIO2_HI = 1.5707963267341256; if (!(typeof MATH_PIO2_HI === "number")) $kava_fail("kava: type MATH_PIO2_HI: number failed (math.kava, line 23)");
const MATH_PIO2_LO = 6.077100506506192e-11; if (!(typeof MATH_PIO2_LO === "number")) $kava_fail("kava: type MATH_PIO2_LO: number failed (math.kava, line 24)");
const MATH_PI = 3.141592653589793; if (!(typeof MATH_PI === "number")) $kava_fail("kava: type MATH_PI: number failed (math.kava, line 25)");
const MATH_PIO2 = 1.5707963267948966; if (!(typeof MATH_PIO2 === "number")) $kava_fail("kava: type MATH_PIO2: number failed (math.kava, line 26)");
const MATH_PIO6 = 0.5235987755982989; if (!(typeof MATH_PIO6 === "number")) $kava_fail("kava: type MATH_PIO6: number failed (math.kava, line 27)");
const MATH_SQRT3 = 1.7320508075688772; if (!(typeof MATH_SQRT3 === "number")) $kava_fail("kava: type MATH_SQRT3: number failed (math.kava, line 28)");

// 2^k for a whole k, by squaring.
function math_two_to(k) {
	let base = 2; if (!(typeof base === "number")) $kava_fail("kava: type base: number failed (math.kava, line 32)");
	let n = k; if (!(typeof n === "number")) $kava_fail("kava: type n: number failed (math.kava, line 33)");
	if (n < 0) {
		base = 0.5;
		n = -n;
	}
	let out = 1; if (!(typeof out === "number")) $kava_fail("kava: type out: number failed (math.kava, line 38)");
	while (n > 0) {
		if (n % 2 === 1) out = out * base;
		base = base * base;
		n = Math.floor(n / 2);
	}
	{ const result = out; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 31)"); return result; }
}

// e^x: x = k ln 2 + r with |r| <= ln 2 / 2, e^r by Taylor to r^13 / 13!.
function math_exp(x) {
	if (x !== x) { const result = x; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 48)"); return result; }
	if (x > 709.78) { const result = Infinity; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 48)"); return result; }
	if (x < -745.2) { const result = 0; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 48)"); return result; }
	const k = Math.round(x / MATH_LN2); if (!(typeof k === "number")) $kava_fail("kava: type k: number failed (math.kava, line 52)");
	const r = (x - k * MATH_LN2_HI) - k * MATH_LN2_LO; if (!(typeof r === "number")) $kava_fail("kava: type r: number failed (math.kava, line 53)");
	let term = 1; if (!(typeof term === "number")) $kava_fail("kava: type term: number failed (math.kava, line 54)");
	let sum = 1; if (!(typeof sum === "number")) $kava_fail("kava: type sum: number failed (math.kava, line 55)");
	let i = 1; if (!(typeof i === "number")) $kava_fail("kava: type i: number failed (math.kava, line 56)");
	while (i <= 13) {
		term = term * r / i;
		sum = sum + term;
		i = i + 1;
	}
	{ const result = sum * math_two_to(k); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 48)"); return result; }
}

// The natural log: x = m 2^e with m in [sqrt(1/2), sqrt(2)), log m as
// 2 atanh((m - 1) / (m + 1)) to the 25th power.
function math_log(x) {
	if (x !== x) { const result = x; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 67)"); return result; }
	if (x < 0) { const result = NaN; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 67)"); return result; }
	if (x === 0) { const result = -Infinity; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 67)"); return result; }
	if (x === Infinity) { const result = Infinity; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 67)"); return result; }
	let m = x; if (!(typeof m === "number")) $kava_fail("kava: type m: number failed (math.kava, line 72)");
	let e = 0; if (!(typeof e === "number")) $kava_fail("kava: type e: number failed (math.kava, line 73)");
	while (m >= 4294967296) {
		m = m / 4294967296;
		e = e + 32;
	}
	while (m < 2.3283064365386963e-10) {
		m = m * 4294967296;
		e = e - 32;
	}
	while (m >= 1.4142135623730951) {
		m = m / 2;
		e = e + 1;
	}
	while (m < 0.7071067811865476) {
		m = m * 2;
		e = e - 1;
	}
	const s = (m - 1) / (m + 1); if (!(typeof s === "number")) $kava_fail("kava: type s: number failed (math.kava, line 90)");
	const s2 = s * s; if (!(typeof s2 === "number")) $kava_fail("kava: type s2: number failed (math.kava, line 91)");
	let power = s; if (!(typeof power === "number")) $kava_fail("kava: type power: number failed (math.kava, line 92)");
	let sum = s; if (!(typeof sum === "number")) $kava_fail("kava: type sum: number failed (math.kava, line 93)");
	let n = 3; if (!(typeof n === "number")) $kava_fail("kava: type n: number failed (math.kava, line 94)");
	while (n <= 25) {
		power = power * s2;
		sum = sum + power / n;
		n = n + 2;
	}
	{ const result = 2 * sum + e * MATH_LN2; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 67)"); return result; }
}

// x^y as e^(y log x); a negative x takes a whole y alone.
function math_pow(x, y) {
	if (y === 0) { const result = 1; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 104)"); return result; }
	if (x !== x || y !== y) { const result = NaN; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 104)"); return result; }
	if (x === 0) {
		if (y > 0) { const result = 0; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 104)"); return result; }
		{ const result = Infinity; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 104)"); return result; }
	}
	if (x < 0) {
		if (Math.floor(y) !== y) { const result = NaN; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 104)"); return result; }
		const magnitude = math_exp(y * math_log(-x)); if (!(typeof magnitude === "number")) $kava_fail("kava: type magnitude: number failed (math.kava, line 113)");
		if (y % 2 === 0) { const result = magnitude; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 104)"); return result; }
		{ const result = -magnitude; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 104)"); return result; }
	}
	{ const result = math_exp(y * math_log(x)); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 104)"); return result; }
}

// sin r for |r| <= pi/4, Taylor to r^17.
function math_sin_near(r) {
	const r2 = r * r; if (!(typeof r2 === "number")) $kava_fail("kava: type r2: number failed (math.kava, line 122)");
	let term = r; if (!(typeof term === "number")) $kava_fail("kava: type term: number failed (math.kava, line 123)");
	let sum = r; if (!(typeof sum === "number")) $kava_fail("kava: type sum: number failed (math.kava, line 124)");
	let n = 2; if (!(typeof n === "number")) $kava_fail("kava: type n: number failed (math.kava, line 125)");
	while (n <= 16) {
		term = -term * r2 / (n * (n + 1));
		sum = sum + term;
		n = n + 2;
	}
	{ const result = sum; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 121)"); return result; }
}

// cos r for |r| <= pi/4, Taylor to r^18.
function math_cos_near(r) {
	const r2 = r * r; if (!(typeof r2 === "number")) $kava_fail("kava: type r2: number failed (math.kava, line 136)");
	let term = 1; if (!(typeof term === "number")) $kava_fail("kava: type term: number failed (math.kava, line 137)");
	let sum = 1; if (!(typeof sum === "number")) $kava_fail("kava: type sum: number failed (math.kava, line 138)");
	let n = 1; if (!(typeof n === "number")) $kava_fail("kava: type n: number failed (math.kava, line 139)");
	while (n <= 17) {
		term = -term * r2 / (n * (n + 1));
		sum = sum + term;
		n = n + 2;
	}
	{ const result = sum; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 135)"); return result; }
}

// sin x or cos x (`shift` 0 or 1 quarter turns): x = k pi/2 + r, the
// quadrant k + shift picking the kernel and the sign.
function math_turned(x, shift) {
	if (x !== x || x === Infinity || x === -Infinity) { const result = NaN; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 150)"); return result; }
	const k = Math.round(x / MATH_PIO2); if (!(typeof k === "number")) $kava_fail("kava: type k: number failed (math.kava, line 152)");
	const r = (x - k * MATH_PIO2_HI) - k * MATH_PIO2_LO; if (!(typeof r === "number")) $kava_fail("kava: type r: number failed (math.kava, line 153)");
	const turns = k + shift; if (!(typeof turns === "number")) $kava_fail("kava: type turns: number failed (math.kava, line 154)");
	const quadrant = turns - 4 * Math.floor(turns / 4); if (!(typeof quadrant === "number")) $kava_fail("kava: type quadrant: number failed (math.kava, line 155)");
	if (quadrant === 0) { const result = math_sin_near(r); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 150)"); return result; }
	if (quadrant === 1) { const result = math_cos_near(r); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 150)"); return result; }
	if (quadrant === 2) { const result = -math_sin_near(r); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 150)"); return result; }
	{ const result = -math_cos_near(r); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 150)"); return result; }
}

function math_sin(x) {
	{ const result = math_turned(x, 0); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 162)"); return result; }
}

function math_cos(x) {
	{ const result = math_turned(x, 1); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 166)"); return result; }
}

function math_tan(x) {
	{ const result = math_sin(x) / math_cos(x); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 170)"); return result; }
}

// atan x: by atan x = pi/2 - atan(1/x) past 1, and atan x = pi/6 +
// atan((x sqrt 3 - 1) / (x + sqrt 3)) past tan(pi/12), then its series.
function math_atan(x) {
	if (x !== x) { const result = x; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 176)"); return result; }
	if (x < 0) { const result = -math_atan(-x); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 176)"); return result; }
	if (x > 1) { const result = MATH_PIO2 - math_atan(1 / x); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 176)"); return result; }
	if (x > 0.2679491924311227) { const result = MATH_PIO6 + math_atan((x * MATH_SQRT3 - 1) / (x + MATH_SQRT3)); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 176)"); return result; }
	const x2 = x * x; if (!(typeof x2 === "number")) $kava_fail("kava: type x2: number failed (math.kava, line 181)");
	let power = x; if (!(typeof power === "number")) $kava_fail("kava: type power: number failed (math.kava, line 182)");
	let sum = x; if (!(typeof sum === "number")) $kava_fail("kava: type sum: number failed (math.kava, line 183)");
	let n = 3; if (!(typeof n === "number")) $kava_fail("kava: type n: number failed (math.kava, line 184)");
	let sign = -1; if (!(typeof sign === "number")) $kava_fail("kava: type sign: number failed (math.kava, line 185)");
	while (n <= 41) {
		power = power * x2;
		sum = sum + sign * power / n;
		sign = -sign;
		n = n + 2;
	}
	{ const result = sum; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 176)"); return result; }
}

// atan2(y, x): atan(y / x), moved by pi into the quadrant of (x, y).
function math_atan2(y, x) {
	if (x !== x || y !== y) { const result = NaN; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 196)"); return result; }
	if (x > 0) { const result = math_atan(y / x); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 196)"); return result; }
	if (x < 0) {
		if (y >= 0) { const result = math_atan(y / x) + MATH_PI; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 196)"); return result; }
		{ const result = math_atan(y / x) - MATH_PI; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 196)"); return result; }
	}
	if (y > 0) { const result = MATH_PIO2; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 196)"); return result; }
	if (y < 0) { const result = -MATH_PIO2; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 196)"); return result; }
	{ const result = 0; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (math.kava, line 196)"); return result; }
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
