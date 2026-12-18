// A comparator may answer an integer: `sort` orders by its sign, which an
// i32 or an i64 holds exactly (an i64 is a safe integer). The city race's
// residents sort by an i64 comparator (benchmark_kava_programs/city.kava). The near miss,
// a comparator answering a string, is refused/comparator-not-number.kava.
function descending(a     , b     )      {
  return b - a;
}

const ids        = [2, 9, 4];
ids.sort((a, b) => descending(a, b));
const ages        = [30, 18, 52];
ages.sort((a, b) => a - b);
print_line(`${ids.join(",")} ${ages.join(",")}`);
