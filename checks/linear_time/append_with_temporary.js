// A known cliff: a temporary appended off the accumulator each pass
// (`s + "!"`) takes the accumulator's bytes, so its next append copies.
// Quadratic by decision (the design's "Decided" (2)); ropes are the later
// option if a real program needs this shape. The piece is 64 bytes, so the
// copies, not the loop, take the time.
const piece = "0123456789abcdef".repeat(4);
let s = "";
let n = 0;
for (let i = 0; i < __N__; i++) { s += piece; const t = s + "!"; n += t.length; }
console.log(n);
