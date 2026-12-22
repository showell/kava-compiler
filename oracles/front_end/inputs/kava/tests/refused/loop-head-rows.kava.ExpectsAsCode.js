// Rows written in a loop's head and taken apart: no array type of one
// scalar holds a pair, so the fix writes them as records (the city race's
// two ways, benchmark_kava_programs/city.kava). The near miss is loop-head-array.kava.
const seen                      = new Map();
for (const [from, to] of [["a", "b"], ["b", "a"]]) seen.set(from, to);
print_line(`${seen.size}`);
