// A value met inside its own walk: join writes it as the empty text, as
// V8 joins a cycle (Runtime's "THE WALKS UNDER WAY").
console.log("first line, written before any cycle");

// join and String of a cyclic array
const b = [1];
b.push(b);
console.log(`${b.join("-")}`);
console.log(String(b));
console.log(`${b} ${b + "!"}`);
const outer = [1, [2]];
outer[1].push(outer);
console.log(`${outer.join(";")} ${String(outer)}`);
// the same array twice, not a cycle
const twice = [7, 8];
console.log(`${[twice, twice].join("|")} ${[[twice], twice].join(",")}`);
console.log(`${[1, [2, [3, [4]]]].join("-")}`);

console.log("last line");
