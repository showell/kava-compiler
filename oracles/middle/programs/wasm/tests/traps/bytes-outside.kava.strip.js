// trap: kava: item read outside the array: `[]`
// A read past a boolean array's end traps, one byte an item
// (wasm/roc/Arrays.roc's `item_shift`), after a read at its last item.
function at(flags, i) { return flags[i]; }
const flags = [true, false, true];
console.log(`${at(flags, 2)}`);
console.log(`${at(flags, 3)}`);
