// An empty array literal with no type: its items are what its pushes put
// in (city.kava's `eldest`).
const DISTRICTS: string[] = ["harbor", "market", "old town"];
const eldest = [];
for (const d of DISTRICTS) eldest.push(d + "!");
const counts = [];
for (let i: i32 = 0; i < 3; ++i) counts.push(i * 1.5);
print_untyped(eldest.length, eldest[2], counts[2]);
function print_untyped(...values) {
  print_line(values.join(" "));
}
