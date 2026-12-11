// Ownership's frees of strings (wasm/roc/LowerOwned.roc's rules O1 and O2, the
// strings' facts Kinds.roc's `owned_strings`): a string a `+`, a `+=` or a
// template makes is freed at its code's return, or in a loop once the site
// has made its next, when no live slot and no stack place still holds it.
// Each function pairs a string that escapes or stays held (kept) with a
// near miss beside it that is freed; a wrong free would let the next
// string land on one still read, and a line would differ from node's. Each
// loop pushes into an array made before it, so no pass hands its heap back.



// Each item's text joined, so a string overwritten in place shows.
function joined(a) {
  let out = ""; if (!(typeof out === "string")) $kava_fail("kava: type out: string failed (string-owned.kava, line 14)");
  for (const s of a) out = out + s + ",";
  { const result = out; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-owned.kava, line 13)"); return result; }
}

// Returned: escapes; the scratch beside it is freed at the return.
function returned(k) {
  const scratch = "s" + k; if (!(typeof scratch === "string")) $kava_fail("kava: type scratch: string failed (string-owned.kava, line 21)");
  const kept = "r" + k + (scratch.length); if (!(typeof kept === "string")) $kava_fail("kava: type kept: string failed (string-owned.kava, line 22)");
  { const result = kept; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-owned.kava, line 20)"); return result; }
}

// Stored into an older object and an older array, and pushed.
function stored(box, into, n) {
  const sums = []; if (!((Array.isArray(sums) && sums.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type sums: number[] failed (string-owned.kava, line 28)");
  for (let i = 0; i < n; i++) {
    const freed = "f" + i; if (!(typeof freed === "string")) $kava_fail("kava: type freed: string failed (string-owned.kava, line 30)");
    box.label = "b" + i;
    into.push("p" + i);
    sums.push((freed.length));
  }
  let t = 0; if (!(typeof t === "number")) $kava_fail("kava: type t: number failed (string-owned.kava, line 35)");
  for (const x of sums) t = t + x;
  { const result = t; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (string-owned.kava, line 27)"); return result; }
}

// A callee that keeps its argument (returns it) and one that only reads it.
function same(s) {
  { const result = s; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-owned.kava, line 41)"); return result; }
}
function width(s) {
  { const result = (s.length); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (string-owned.kava, line 44)"); return result; }
}
function passed(n) {
  const all = []; if (!((Array.isArray(all) && all.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type all: string[] failed (string-owned.kava, line 48)");
  let w = 0; if (!(typeof w === "number")) $kava_fail("kava: type w: number failed (string-owned.kava, line 49)");
  for (let i = 0; i < n; i++) {
    const read = "w" + i; if (!(typeof read === "string")) $kava_fail("kava: type read: string failed (string-owned.kava, line 51)");
    w = w + width(read);
    const kept = same("k" + i); if (!(typeof kept === "string")) $kava_fail("kava: type kept: string failed (string-owned.kava, line 53)");
    all.push(kept);
  }
  { const result = joined(all) + w; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-owned.kava, line 47)"); return result; }
}

// Aliases: `t = s; s += "x"` with `t` read after, and a plain churn beside.
function aliased(n) {
  const all = []; if (!((Array.isArray(all) && all.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type all: string[] failed (string-owned.kava, line 61)");
  let s = "a"; if (!(typeof s === "string")) $kava_fail("kava: type s: string failed (string-owned.kava, line 62)");
  for (let i = 0; i < n; i++) {
    const t = s; if (!(typeof t === "string")) $kava_fail("kava: type t: string failed (string-owned.kava, line 64)");
    s += "x";
    const churn = "c" + i; if (!(typeof churn === "string")) $kava_fail("kava: type churn: string failed (string-owned.kava, line 66)");
    all.push(t + (churn.length));
  }
  { const result = joined(all) + s; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-owned.kava, line 60)"); return result; }
}

// Carried by its variable: `s += "x"` reads `s`, the first string or the
// site's last, a merge only (Escapes.roc), so each earlier string is freed
// once the next is made. A copy of `s` is returned, never `s`.
function carried(n) {
  let s = "c"; if (!(typeof s === "string")) $kava_fail("kava: type s: string failed (string-owned.kava, line 76)");
  for (let i = 0; i < n; i++) {
    s += i % 5 === 0 ? "y" : "x";
    const churn = "q" + i; if (!(typeof churn === "string")) $kava_fail("kava: type churn: string failed (string-owned.kava, line 79)");
    s += (churn.length) > 2 ? "" : "-";
  }
  { const result = s + "."; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-owned.kava, line 75)"); return result; }
}

// The near misses: `s` returned after its loop, pushed every third pass,
// and handed to a callee that keeps it (`same`) every other pass.
function carriedOut(n) {
  let s = "r"; if (!(typeof s === "string")) $kava_fail("kava: type s: string failed (string-owned.kava, line 88)");
  for (let i = 0; i < n; i++) {
    s += i % 4 === 0 ? "y" : "x";
    const churn = "q" + i; if (!(typeof churn === "string")) $kava_fail("kava: type churn: string failed (string-owned.kava, line 91)");
    s += (churn.length) > 2 ? "" : "-";
  }
  { const result = s; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-owned.kava, line 87)"); return result; }
}
function carriedPushed(n) {
  const all = []; if (!((Array.isArray(all) && all.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type all: string[] failed (string-owned.kava, line 97)");
  let s = "p"; if (!(typeof s === "string")) $kava_fail("kava: type s: string failed (string-owned.kava, line 98)");
  for (let i = 0; i < n; i++) {
    s += "x";
    if (i % 3 === 0) all.push(s);
    const churn = "q" + i; if (!(typeof churn === "string")) $kava_fail("kava: type churn: string failed (string-owned.kava, line 102)");
    all.push(churn);
  }
  { const result = joined(all) + s; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-owned.kava, line 96)"); return result; }
}
function carriedHanded(n) {
  const all = []; if (!((Array.isArray(all) && all.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type all: string[] failed (string-owned.kava, line 108)");
  let s = "h"; if (!(typeof s === "string")) $kava_fail("kava: type s: string failed (string-owned.kava, line 109)");
  for (let i = 0; i < n; i++) {
    s += "x";
    if (i % 2 === 0) all.push(same(s));
    const churn = "q" + i; if (!(typeof churn === "string")) $kava_fail("kava: type churn: string failed (string-owned.kava, line 113)");
    all.push(churn);
  }
  { const result = joined(all); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-owned.kava, line 107)"); return result; }
}

// Constants assigned then concatenated: the constant is never freed.
function constants(n) {
  const all = []; if (!((Array.isArray(all) && all.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type all: string[] failed (string-owned.kava, line 121)");
  for (let i = 0; i < n; i++) {
    let s = "const"; if (!(typeof s === "string")) $kava_fail("kava: type s: string failed (string-owned.kava, line 123)");
    s = s + i;
    const t = "const" + ""; if (!(typeof t === "string")) $kava_fail("kava: type t: string failed (string-owned.kava, line 125)");
    all.push(t);
    all.push(s.length > 5 ? "long" : "short");
  }
  { const result = joined(all); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-owned.kava, line 120)"); return result; }
}

// A number's text inside templates, a callee's text in the middle.
function templates(n) {
  const sums = []; if (!((Array.isArray(sums) && sums.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type sums: number[] failed (string-owned.kava, line 134)");
  let last = ""; if (!(typeof last === "string")) $kava_fail("kava: type last: string failed (string-owned.kava, line 135)");
  for (let i = 0; i < n; i++) {
    const t = `${i}:${returned(i)}:${i * 0.25}`; if (!(typeof t === "string")) $kava_fail("kava: type t: string failed (string-owned.kava, line 137)");
    sums.push((t.length));
    last = t;
  }
  let w = 0; if (!(typeof w === "number")) $kava_fail("kava: type w: number failed (string-owned.kava, line 141)");
  for (const x of sums) w = w + x;
  { const result = last + "/" + w; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-owned.kava, line 133)"); return result; }
}

// Kept across a `break`: the last string made is read past the loop.
function broken(n) {
  const sums = []; if (!((Array.isArray(sums) && sums.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type sums: number[] failed (string-owned.kava, line 148)");
  let last = "none"; if (!(typeof last === "string")) $kava_fail("kava: type last: string failed (string-owned.kava, line 149)");
  for (let i = 0; i < 1000; i++) {
    last = "b" + i + "-" + i * 3;
    sums.push((last.length));
    if (i >= n) break;
  }
  { const result = last + sums.length; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-owned.kava, line 147)"); return result; }
}

const box = { label: "", n: 0 }; if (!(($kava_is_record(box, ["label", "n"]) && typeof box.label === "string" && typeof box.n === "number"))) $kava_fail("kava: type box: Box failed (string-owned.kava, line 158)");
const into = []; if (!((Array.isArray(into) && into.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type into: string[] failed (string-owned.kava, line 159)");
let total = 0; if (!(typeof total === "number")) $kava_fail("kava: type total: number failed (string-owned.kava, line 160)");
for (let i = 0; i < 30; i++) {
  total = total + stored(box, into, i) + (returned(i).length);
}
console.log(total, box.label, joined(into).length);
console.log(returned(7), passed(6));
console.log(aliased(5));
console.log(constants(4));
console.log(templates(12));
console.log(broken(9), broken(2000));
console.log(carried(40), carriedOut(30));
console.log(carriedPushed(12), carriedHanded(10));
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
