// One class of many typed methods, each with several typed parameters and
// no body to speak of (kava/compile_scaling.shale writes the `//@ repeat`
// block n times).
//
// **IT STRESSES** what the reader records once a typed parameter: each
// method's signature (KavaReader's `with_signature`) appends its named,
// typed parameters to KavaState.typed_parameters, a list that grows across
// the whole program, and the type rules walk it once. `with_signature`
// takes that list out of the reader while the reader still holds it
// (quality_assurance/check_roc_reads_no_record_after_a_call_took_it.shale's field_taken shape), so a build that copied
// the list at its first growth would cost the typed parameters so far a
// method: quadratic in the program's typed methods. It counts linear
// (2026-12-05; 1.97, 1.99, 1.99 a doubling): the build copies nothing there.
//
// Such a copy is cheap beside a method's own cost (each costs the passes
// over a million instructions), so its slope shows only past a few hundred
// methods, and kava under valgrind ran out of memory (valgrind's brk
// segment) on a program of 320 methods of twelve parameters each.
// So the bound is tighter than linear's 2.15. Its plant is that copy made
// real (`var $typed = reader.typed_parameters.map(|p| p)`), which counts
// 2.01, 2.06, 2.13 a doubling, past the bound.
//
// The methods share one class on purpose: a program of many classes is
// classes.kava's.
//
//@ n 20
//@ bound 2.08
class Gauge {
  level = 0;
//@ repeat
  moved_K(a, b, c, d, e, f) { if (!($kava_is_i64(a))) $kava_fail("kava: type a: i64 failed (methods.kava, line 31)"); if (!($kava_is_i64(b))) $kava_fail("kava: type b: i64 failed (methods.kava, line 31)"); if (!($kava_is_i64(c))) $kava_fail("kava: type c: i64 failed (methods.kava, line 31)"); if (!($kava_is_i64(d))) $kava_fail("kava: type d: i64 failed (methods.kava, line 31)"); if (!($kava_is_i64(e))) $kava_fail("kava: type e: i64 failed (methods.kava, line 31)"); if (!($kava_is_i64(f))) $kava_fail("kava: type f: i64 failed (methods.kava, line 31)");}
  kept_K(a, b, c, d, e, f) { if (!($kava_is_i64(a))) $kava_fail("kava: type a: i64 failed (methods.kava, line 32)"); if (!($kava_is_i64(b))) $kava_fail("kava: type b: i64 failed (methods.kava, line 32)"); if (!($kava_is_i64(c))) $kava_fail("kava: type c: i64 failed (methods.kava, line 32)"); if (!($kava_is_i64(d))) $kava_fail("kava: type d: i64 failed (methods.kava, line 32)"); if (!($kava_is_i64(e))) $kava_fail("kava: type e: i64 failed (methods.kava, line 32)"); if (!($kava_is_i64(f))) $kava_fail("kava: type f: i64 failed (methods.kava, line 32)");}
//@ end
}
console.log(1);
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
