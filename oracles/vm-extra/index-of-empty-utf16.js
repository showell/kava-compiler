// holds: indexOf and includes of the empty string from each position of
// text with characters past U+FFFF: found where the search starts, a
// pair's low half too, and at the length past the end; and of a phrase
// from a low half, found at the next character on.
const s = "ab😀cd😀ef";
const found = [];
for (let i = -1; i <= s.length + 1; i++) found.push(s.indexOf("", i));
console.log(found.join(","));
console.log(s.includes("", 3), s.includes("", 99), s.indexOf("c", 3), s.indexOf("😀", 3), s.indexOf("😀", 6), "😀".indexOf("", 1));
