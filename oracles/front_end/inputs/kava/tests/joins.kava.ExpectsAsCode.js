// A typed array, or an array of records, meets one of its own type at
// `||`, `?:` and `??`, so what each gives keeps the type and its stores are
// held: the near misses of refused/join-*.kava. A place's type is given to
// a fresh `[]` on a side of `?:` and of `||`, and a local typed where it is
// declared joins.
const xs            = [true, false];
const none            = [];
const ys = xs || none;
ys[0] = false;
const zs            = xs.length > 1 ? xs : [];
zs[1] = true;
const ws            = xs || [];
let u            = [];
const vs = xs.length > 5 ? u : xs;
console.log(ws.length, vs.length);
const rs               = [{ a: 1 }];
const others               = [{ a: 5 }];
const qs = rs ?? others;
qs[0] = { a: 2 };
const n      = 3;
const k = xs[1] ? n : 4;
for (const c of xs) {
  if (c) console.log("yes"); else console.log("no");
}
console.log(rs[0].a, k);
