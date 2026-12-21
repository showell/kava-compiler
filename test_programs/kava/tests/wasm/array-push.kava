// `push`: the new length it answers, an array grown past its first room
// of 4 and on past many doublings, and its items still in place.
const a: number[] = [];
print_line(`${a.push(7)} ${a.push(8)}`);
for (let i: i32 = 0; i < 1000; ++i) a.push(to_number(i) * 0.5);
print_line(`${a.length} ${a[0]} ${a[1]} ${a[2]} ${a[501]} ${a[1001]}`);
let t: number = 0;
for (const x of a) t = t + x;
print_line(`${t}`);
const b: i32[] = [1, 2, 3, 4];
b.push(5);
b[5] = 6;
print_line(`${b.length} ${b[4]} ${b[5]}`);
