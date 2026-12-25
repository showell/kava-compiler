// Writes to each kind of field, `=`, `+=`, `++` and `--`, each a statement
// of its own.
const o: { n: i32, ok: boolean, s: string, a: i32[], p: { q: i32 } } = { n: 1, ok: false, s: "a", a: [1], p: { q: 0 } };
o.n = o.n + 41;
o.ok = !o.ok;
o.s = o.s + "b";
o.s += "c";
o.a = [5, 6];
o.a.push(7);
o.a[0] = 9;
o.p = { q: 10 };
o.p.q += 5;
print_line(`${o.n} ${o.ok ? "ok" : "not ok"} ${o.s} ${o.a.length} ${o.a[0]} ${o.a[2]} ${o.p.q}`);
const before: i32 = o.n;
++o.n;
const once: i32 = o.n;
++o.n;
const twice: i32 = o.n;
--o.n;
--o.n;
print_line(`${before} ${once} ${twice} ${twice} ${o.n}`);
let total: i32 = 0;
for (let i: i32 = 0; i < 10; ++i) {
  o.n += i;
  o.p.q = i * 2;
  total = total + o.p.q;
}
print_line(`${o.n} ${total} ${o.p.q}`);
const counts: { hits: i32, misses: i32 } = { hits: 0, misses: 0 };
for (let i: i32 = 0; i < 100; ++i) {
  if (i % 3 === 0) ++counts.hits;
  else counts.misses += 1;
}
print_line(`${counts.hits} ${counts.misses}`);
