// A method of an object a function returns, its closures over `sum`, met by
// typed code. The near miss is closure-state.kava.
function makeChecksum() {
  let sum = 7;
  return {
    add(text) {
      for (const ch of text) sum = (sum * 31 + ch.char_code_at(0)) % 1000003;
    },
    value: () => sum,
  };
}

const checksum = makeChecksum();
checksum.add("harbor");
const sums: i32[] = [];
sums.push(checksum.value());
print_line(`${sums.join(",")}`);
