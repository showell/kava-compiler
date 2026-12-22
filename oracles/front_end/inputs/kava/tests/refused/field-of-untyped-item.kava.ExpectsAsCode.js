// A field of an item of an array with no type: the array is why, and the
// fix types the array, not the field (the city race's ledgers,
// benchmark_kava_programs/city.kava). The near miss is record-index.kava.
                             

const ledgers = [1, 2].map(() => ({ sum: 7 }));
const first           = { sum: ledgers[0].sum };
print_line(`${first.sum}`);
