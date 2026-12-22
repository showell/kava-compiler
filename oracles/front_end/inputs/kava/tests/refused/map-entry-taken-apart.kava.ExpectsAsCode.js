// A typed Map's entry taken apart past `[key, value]`: the inner pattern's
// names take no type. The near miss names the value and reads its fields,
// as benchmark_kava_programs/city.kava's census does.
                                            

const byDistrict                     = new Map();
byDistrict.set("harbor", { people: 2, totalAge: 80 });
let total      = 0;
for (const [district, count] of byDistrict) total += count.people;
for (const [district, { people, totalAge }] of byDistrict) total += people;
print_line(`${total}`);
