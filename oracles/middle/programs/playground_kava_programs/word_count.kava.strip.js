// Word count
const TEXT = "the quick brown fox jumps over the lazy dog the fox"; // the words counted
const TOP = 3; // how many of the most used words are printed

const counts = new Map();
for (const w of TEXT.split(" ")) counts.set(w, (counts.get(w) ?? 0) + 1);
console.log([...counts].map(([w, n]) => `${w}: ${n}`).join(", "));
const top = [...counts].sort((a, b) => b[1] - a[1]);
console.log(top.slice(0, TOP).map(([w, n]) => `${w} ${n}`).join(", "));
