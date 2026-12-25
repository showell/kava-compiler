// A comparator's parameters take the items' type by position, so it takes
// exactly two plain ones: a third, a rest or a default would be typed as an
// item and hold something else. The near miss is sort-records.kava.
const xs: i32[] = [3, 1, 2];
xs.sort((a, b, c) => a - b);
print_line(`${xs.join(",")}`);
