function got(m                  , k        )      {
  return m?.get(k);
}
const m                   = new Map();
m.set("a", 7);
console.log(got(m, "a"));
console.log(got(m, "b"));
