// An array nested __N__ deep (each a one-item array holding the last), then
// turned into text. Linear: text_of keeps the arrays it is inside of as a
// set, so each level's cycle check is one look, not a walk of the path.
// It refuses an array nested past 1000, so 4N stays at most 1000.
let a = [1];
for (let i = 1; i < __N__; i++) { a = [a]; }
const s = "" + a;
console.log(s);
