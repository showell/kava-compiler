// Deep ownership: owned values handed into an owned Map, Array and record,
// read in place while they are there (lent), and moved out with `take`,
// kava's method on a Map and an Array. Items that are values (a `number[]`'s,
// a string's) are shared freely; a loop's and a callback's items over an
// owned container are lent to them.
function attempt(what, run) {
  try {
    console.log(what, "gave", run());
  } catch (e) {
    console.log(what, "threw:", e.message);
  }
}

function longest(rows) { rows = $kava_lend(rows, "kava: lent rows failed: it was written (containers.kava, line 14)");
  let best = 0;
  for (const row of rows) {
    if (row.length > best) best = row.length;
  }
  return best;
}

function drain(queue) {
  const head = queue[$kava_take()](0);
  return head.length;
}

function peek(m) {
  return m[$kava_take()]("a");
}

let shelves = new Map(); if (!((shelves instanceof Map && Array.from(shelves).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && (Array.isArray($kava_value_1) && $kava_value_1.every(($kava_item_2) => typeof $kava_item_2 === "number")))))) $kava_fail("kava: type shelves: Map<string, number[]> failed (containers.kava, line 31)");
let a = [1, 2]; if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type a: number[] failed (containers.kava, line 32)");
let b = [3, 4, 5]; if (!((Array.isArray(b) && b.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type b: number[] failed (containers.kava, line 33)");
shelves.set("a", ((v) => (a = $kava_poison("kava: a is spent: it was handed over (containers.kava, line 34)"), v))($kava_live(a)));
shelves.set("b", ((v) => (b = $kava_poison("kava: b is spent: it was handed over (containers.kava, line 35)"), v))($kava_live(b)));
console.log($kava_held(shelves.get("a"), "`get`", "containers.kava, line 36, column 21").length, $kava_item($kava_held(shelves.get("b"), "`get`", "containers.kava, line 36, column 46"), (2), "`[]`", "containers.kava, line 36, column 54"), shelves.has("a"));
$kava_held(shelves.get("a"), "`get`", "containers.kava, line 37, column 9").push(9);
console.log($kava_held(shelves.get("a"), "`get`", "containers.kava, line 38, column 21").join(","));
const taken = $kava_held(shelves[$kava_take()]("a"), "`take`", "containers.kava, line 39, column 23");
console.log(taken.join(","), shelves.has("a"), shelves.size);
let c = [7]; if (!((Array.isArray(c) && c.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type c: number[] failed (containers.kava, line 41)");
shelves.set("c", ((v) => (c = $kava_poison("kava: c is spent: it was handed over (containers.kava, line 42)"), v))($kava_live(c)));
let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (containers.kava, line 43)");
for (const [key, row] of shelves) total = $kava_i64(total + ( $kava_i64(row.length + key.length, "`+`", "containers.kava, line 44, column 55")), "`+=`", "containers.kava, line 44, column 41");
console.log(total);

let queue = [];
let first = ["x", "y"];
let second = ["z"];
queue.push(((v) => (first = $kava_poison("kava: first is spent: it was handed over (containers.kava, line 50)"), v))($kava_live(first)));
queue.push(((v) => (second = $kava_poison("kava: second is spent: it was handed over (containers.kava, line 51)"), v))($kava_live(second)));
console.log(longest($kava_lend(queue, "kava: lent queue failed: it was written (containers.kava, line 52)")), lengths_joined($kava_lend(queue, "kava: lent queue failed: it was written (containers.kava, line 52)")));
console.log(drain(queue), queue.length, first_joined($kava_lend(queue, "kava: lent queue failed: it was written (containers.kava, line 53)")));

let box = { items: [1, 2, 3], label: "box" };
let more = [4];
box.items = ((v) => (more = $kava_poison("kava: more is spent: it was handed over (containers.kava, line 57)"), v))($kava_live(more));
console.log(box.items.length, box.label.length);
attempt("a use after `= own`", () => $kava_live(more).length);

let point = { x: 1, y: 2 }; if (!(($kava_is_record(point, ["x", "y"]) && typeof point.x === "number" && typeof point.y === "number"))) $kava_fail("kava: type point: { x: number, y: number } failed (containers.kava, line 61)");
const px = point.x;
let counts = [3, 1, 2]; if (!((Array.isArray(counts) && counts.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type counts: number[] failed (containers.kava, line 63)");
const smallest = $kava_item(counts, (1), "`[]`", "containers.kava, line 64, column 24");
let sum = 0; if (!(typeof sum === "number")) $kava_fail("kava: type sum: number failed (containers.kava, line 65)");
for (const n of counts) sum += n;
console.log(px, smallest, sum);

let word = "kava";
const letter = word[0];
console.log(letter);

attempt("a take of a lent Map", () => peek($kava_lend(new Map([["a", [1]]]), "kava: lent new Map([[\"a\", [1]]]) failed: it was written (containers.kava, line 73)")));
attempt("a take of an object", () => ({ k: 1 })[$kava_take()]("k"));
attempt("a take past the end", () => [1][$kava_take()](3));

// Untyped, as `queue` is: its rows' lengths, joined, and its first row.
function lengths_joined(rows) { rows = $kava_lend(rows, "kava: lent rows failed: it was written (containers.kava, line 78)");
  return rows.map((row) => row.length).join(",");
}

function first_joined(rows) { rows = $kava_lend(rows, "kava: lent rows failed: it was written (containers.kava, line 82)");
  return rows[0].join("");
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
