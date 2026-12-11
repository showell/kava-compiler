// Kava: own, lent and inout
// kava knows who owns each array. `own` hands a value over, and the giver
// may not touch it again; `lent` lends it to read, and `inout` lends it to
// change in place. kava proves before the program runs that no value is used
// after it was handed over and that no loan is misused, then strips the words
// out, and the interpreter runs the plain JavaScript that is left.
//
// Scan down to the CHANGE markers: each names a one-line edit kava refuses.

// Puts an item in the cart, which it borrows to change.
function add(cart, item) {
  $kava_live(cart).push(item);
}

// How many times the item is in the cart, which it borrows to read.
function count(cart, item) { cart = $kava_lend(cart, "kava: lent cart failed: it was written (shopping_cart_ownership.kava, line 16)");
  let n = 0; if (!($kava_is_i64(n))) $kava_fail("kava: type n: i64 failed (shopping_cart_ownership.kava, line 17)");
  // CHANGE: `n++` to `cart.push(item)`, and kava refuses: `cart` is lent
  // to read here, and a push would change it.
  for (const c of $kava_live(cart)) if (c === item) (n = $kava_i64(n + 1, "`++`", "shopping_cart_ownership.kava, line 20, column 42"), n - 1);
  { const result = n; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (shopping_cart_ownership.kava, line 16)"); return result; }
}

// The cart, which it takes for good, as one line.
function checkout(cart) {
  let receipt = "";
  for (const c of $kava_live(cart)) receipt += c + " ";
  { const result = ((v) => (receipt = $kava_poison("kava: receipt is spent: it was handed over (shopping_cart_ownership.kava, line 28)"), v))($kava_live(receipt)); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (shopping_cart_ownership.kava, line 25)"); return result; }
}

let cart = []; if (!((Array.isArray(cart) && cart.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type cart: string[] failed (shopping_cart_ownership.kava, line 31)");
add($kava_live(cart), "apples");
add($kava_live(cart), "bread");
add($kava_live(cart), "apples");
console.log("apples:", count($kava_lend($kava_live(cart), "kava: lent cart failed: it was written (shopping_cart_ownership.kava, line 35)"), "apples"));
console.log("the cart holds", $kava_live(cart).length, "items");
// CHANGE: drop `own`, and kava refuses: a handover is said at the call,
// so the reader sees the cart go.
const receipt = checkout(((v) => (cart = $kava_poison("kava: cart is spent: it was handed over (shopping_cart_ownership.kava, line 39)"), v))($kava_live(cart))); if (!(typeof receipt === "string")) $kava_fail("kava: type receipt: string failed (shopping_cart_ownership.kava, line 39)");
// CHANGE: add `, cart.length` after `receipt`, and kava refuses: `checkout`
// took the cart, so it is spent here and no longer ours to read.
console.log("receipt:", $kava_live(receipt));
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
