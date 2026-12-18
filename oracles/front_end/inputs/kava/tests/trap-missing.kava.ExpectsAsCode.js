// A Map's `get` of a key it doesn't hold traps: the near miss reads a key
// it holds, then the missing one stops the program.
function balance(m                  , name        )      {
  return m.get(name);
}
const m                   = new Map();
m.set("ada", 70);
print_line(`${balance(m, "ada")}`);
print_line(`${balance(m, "alan")}`);
