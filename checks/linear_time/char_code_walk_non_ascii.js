// The font's shape on non-ASCII text: charCodeAt at every UTF-16 unit of
// a text with 2-, 3- and 4-byte characters, with an index read and an
// indexOf from each position beside it (the text's UTF-16 index is built
// once, at the first read, not a scan a read).
const s = "aé😀–".repeat(__N__ / 5);
let t = 0;
for (let i = 0; i < s.length; i++) {
  t += s.charCodeAt(i);
  if (i % 5 === 1) t += s[i].length + s.indexOf("–", i);
}
console.log(t);
