// A Map's `get` of a key it doesn't hold traps: the near miss reads a key
// it holds, then the missing one stops the program.
function balance(m: Map<string, i64>, name: string): i64 {
  return m.get(name);
}
const m: Map<string, i64> = new Map();
m.set("ada", 70);
print_line(`${balance(m, "ada")}`);
print_line(`${balance(m, "alan")}`);
