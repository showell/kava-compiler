// An array nested __N__ deep (each a one-item array holding the last), then
// turned into text 40 times. Linear: text_of keeps the arrays it is inside
// of as a set, so each level's cycle check is one look, not a walk of the
// path. It refuses an array nested past 1000, so 4N stays at most 1000.
// The conversion is repeated so its words outweigh the build's, whose
// first collection (at 1024 cells) falls inside 4N's run but not N's.
let a = [1];
for (let i = 1; i < __N__; i++) { a = [a]; }
let n = 0;
for (let k = 0; k < 40; k++) { n += ("" + a).length; }
console.log(n);
