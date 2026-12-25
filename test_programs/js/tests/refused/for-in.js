// `for ... in` walks an object's keys and its prototype's; kava reads only
// `for ... of` over Object.keys.
const o = { a: 1 };
for (const k in o) console.log(k);
