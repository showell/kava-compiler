// Typed Maps and Sets (LANGUAGE.md, "Maps and Sets"): keys, values and
// items held to their types, `get` the value type, and the walks typed.
// The bank port's accounts by name motivated them (kava/tests/bank/).
                                

function total(accounts                      )      {
  let sum      = 0;
  for (const name of accounts.keys()) sum += accounts.get(name).balance;
  return sum;
}

function counted(words          )                   {
  const counts                   = new Map();
  for (const w of words) {
    if (counts.has(w)) counts.set(w, counts.get(w) + 1);
    else counts.set(w, 1);
  }
  return counts;
}

function distinct(ids       )      {
  const seen           = new Set();
  for (const id of ids) seen.add(id);
  let sum      = 0;
  for (const id of seen) sum += id;
  return sum + seen.size;
}

const accounts                       = new Map();
accounts.set("ada", { balance: 70 });
accounts.set("alan", { balance: 35 });
accounts.get("ada").balance += 5;
const counts                   = counted(["a", "b", "a"]);
let most      = 0;
for (const n of counts.values()) if (n > most) most = n;
print_line(`${total(accounts)} ${counts.get("a")} ${counts.size} ${most} ${distinct([4, 4, 7])} ${accounts.delete("alan")} ${accounts.has("alan")}`);
