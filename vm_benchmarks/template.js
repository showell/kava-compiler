// A template literal of 10 expressions and 11 text chunks (the last one
// empty), built 50,000 times.
let length = 0;
let last = "";
for (let i = 0; i < 50000; ++i) {
  const a = i;
  const b = i + 1;
  last = `p0=${a},p1=${b},p2=${a},p3=${b},p4=${a},p5=${b},p6=${a},p7=${b},p8=${a},p9=${b}`;
  length = length + last.length;
}
console.log(length, last);
