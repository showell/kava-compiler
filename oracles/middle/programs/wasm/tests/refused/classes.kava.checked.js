// refused: not compiled yet: a function value (closures come later) (line 24, column 3)
// Classes: instances of a known shape, a constructor setting fields from its parameters and literals, methods called directly, `this` read and
// written, a method's boolean and number results, instances through
// functions and in variables, and more fields than an object's first
// entries hold.

class Account {
  name = "";
  balance = 0;
  deposits = 0;
  withdrawals = 0;
  declined = 0;
  open = false;

  constructor(name, balance) { if (!(typeof name === "string")) $kava_fail("kava: type name: string failed (classes.kava, line 15)"); if (!($kava_is_i32(balance))) $kava_fail("kava: type balance: i32 failed (classes.kava, line 15)");
    this.name = name;
    this.balance = balance;
    this.deposits = 0;
    this.withdrawals = 0;
    this.declined = 0;
    this.open = true;
  }

  deposit(amount) { if (!($kava_is_i32(amount))) $kava_fail("kava: type amount: i32 failed (classes.kava, line 24)");
    this.balance = $kava_i32(this.balance + ( amount), "`+=`", "classes.kava, line 25, column 18");
    this.deposits = $kava_i32(this.deposits + ( 1), "`+=`", "classes.kava, line 26, column 19");
  }

  withdraw(amount) { if (!($kava_is_i32(amount))) $kava_fail("kava: type amount: i32 failed (classes.kava, line 29)");
    if (amount > this.balance) {
      this.declined = $kava_i32(this.declined + ( 1), "`+=`", "classes.kava, line 31, column 21");
      { const result = false; if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (classes.kava, line 29)"); return result; }
    }
    this.balance = $kava_i32(this.balance - ( amount), "`-=`", "classes.kava, line 34, column 18");
    this.withdrawals = $kava_i32(this.withdrawals + ( 1), "`+=`", "classes.kava, line 35, column 22");
    { const result = true; if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (classes.kava, line 29)"); return result; }
  }

  label() {
    { const result = this.name + ": " + this.balance; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (classes.kava, line 39)"); return result; }
  }
}

class Counter {
  count = 0;

  constructor(start) { if (!($kava_is_i64(start))) $kava_fail("kava: type start: i64 failed (classes.kava, line 47)");
    this.count = start;
  }

  next() {
    this.count = $kava_rem_i64(($kava_i64(this.count * 48271, "`*`", "classes.kava, line 52, column 30")) , 2147483647, "`%`", "classes.kava, line 52, column 39");
    { const result = this.count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (classes.kava, line 51)"); return result; }
  }
}

function moved(from, to, amount) {
  if (from !== to && from.withdraw(amount)) {
    to.deposit(amount);
    { const result = true; if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (classes.kava, line 57)"); return result; }
  }
  { const result = false; if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (classes.kava, line 57)"); return result; }
}

function main() {
  const a = new Account("alice", 100); if (!(a instanceof Account)) $kava_fail("kava: type a: Account failed (classes.kava, line 66)");
  const b = new Account("bob", 5); if (!(b instanceof Account)) $kava_fail("kava: type b: Account failed (classes.kava, line 67)");
  console.log(a.label(), b.label());
  console.log($kava_edge_moved(moved)(a, b, 30), $kava_edge_moved(moved)(b, a, 500), $kava_edge_moved(moved)(a, a, 1));
  console.log(a.label(), b.label());
  console.log(a.deposits, a.withdrawals, a.declined, b.deposits, b.declined, a.open);
  const c = new Counter(7); if (!(c instanceof Counter)) $kava_fail("kava: type c: Counter failed (classes.kava, line 72)");
  let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (classes.kava, line 73)");
  for (let i = 0; i < 5; (i = $kava_i32(i + 1, "`++`", "classes.kava, line 74, column 32"), i - 1)) total = $kava_rem_i64(($kava_i64(total + c.next(), "`+`", "classes.kava, line 74, column 51")) , 1000003, "`%`", "classes.kava, line 74, column 63");
  console.log(c.count, total);
  console.log(a === b, a === a);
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
function $kava_edge_moved(f) {
  return (...$kava_a) => { if (!($kava_a[0] instanceof Account)) $kava_fail("kava: type from: Account failed (classes.kava, line 57)"); if (!($kava_a[1] instanceof Account)) $kava_fail("kava: type to: Account failed (classes.kava, line 57)"); if (!($kava_is_i32($kava_a[2]))) $kava_fail("kava: type amount: i32 failed (classes.kava, line 57)"); return f(...$kava_a); };
}
