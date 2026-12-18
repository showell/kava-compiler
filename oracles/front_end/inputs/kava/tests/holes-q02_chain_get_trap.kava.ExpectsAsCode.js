function got(m                  , k        )      {
  return m?.get(k);
}
const m                   = new Map();
m.set("a", 7);
print_line(`${got(m, "a")}`);
print_line(`${got(m, "b")}`);
