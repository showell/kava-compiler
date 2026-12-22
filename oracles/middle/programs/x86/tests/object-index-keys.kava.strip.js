// An object's index keys written among its named keys, in any order: every
// key reads back by name and by index, past the count from which an
// object's keys are hashed too, and a key written again keeps its last
// value.
const indexed = {};
indexed[3] = "three";
indexed[0] = "zero";
indexed["1"] = "one";
console.log(`index ${indexed[0]} ${indexed["0"]} ${indexed[1]} ${indexed[3]} ${indexed[2]}`);

const mixed = { name: "m", kind: "k" };
mixed[2] = "two";
mixed["0"] = "zero";
mixed.size = 5;
console.log(`mixed ${mixed.name} ${mixed.kind} ${mixed[2]} ${mixed[0]} ${mixed.size}`);

const late = {};
late[7] = "seven";
late.x = 1;
late.y = 2;
late[1] = "one";
late.z = 3;
late[4] = "four";
console.log(`late ${late[7]} ${late.x} ${late.y} ${late[1]} ${late.z} ${late["4"]}`);

// Past the count from which an object's keys are hashed, so the table is
// rebuilt after each index key goes in among the entries.
const big = {};
for (let i = 0; i < 12; ++i) big["k" + i] = i;
big[5] = "five";
big[2] = "two";
big.last = true;
big[9] = "nine";
console.log(`${big.k0} ${big.k11} ${big[2]} ${big[5]} ${big[9]} ${big.last} ${big["5"]}`);
big[5] = "FIVE";
big.k3 = 33;
console.log(`${big[5]} ${big.k3} ${big.k4}`);

// A key written again keeps its last value.
const again = { a: 1 };
again[1] = "one";
again.a = 2;
again[1] = "uno";
again[0] = "zero";
console.log(`again ${again.a} ${again[1]} ${again[0]}`);

// An instance's index keys go after its hidden keys (its mark and its
// classes'), so it stays an instance: its methods, instanceof and its fields
// read as before. An error's the same way.
class P {
  constructor() {
    this.a = 1;
    this.b = 2;
    this.c = 3;
  }
  sum() {
    return this.a + this.b + this.c + this[0];
  }
}
class Q extends P {
  constructor() {
    super();
    this.d = 4;
  }
}
const q = new Q();
q[3] = "x";
q[0] = 10;
q.e = 5;
console.log(`${q.sum()} ${q instanceof P} ${q instanceof Q} ${q[0]} ${q[3]} ${q.a} ${q.d} ${q.e}`);
const e = new Error("boom");
e[1] = 1;
e[0] = 0;
console.log(`${e.message} ${e.name} ${e[0]} ${e[1]}`);
try {
  throw e;
} catch (x) {
  console.log(`${x.message} ${x[1]}`);
}
