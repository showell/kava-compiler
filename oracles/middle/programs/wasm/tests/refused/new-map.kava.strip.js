// refused: refused: `new Map`: a Map isn't compiled yet (line 2, column 32)
const m = new Map();
m.set("a", 1);
console.log(m.size);
