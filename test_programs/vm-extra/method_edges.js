// The text value's string methods at their edges: empty texts, negative,
// past-the-end and NaN positions, empty phrases and separators, a text
// built by appends, and multibyte text.
const texts = ["", "a", "  hi there \t\n", "a,b,,c", "abcabc", "   ", "x"];
for (const s of texts) {
  console.log("[" + s + "]", s.length, s.trim() + "|", s.trimStart() + "|", s.trimEnd() + "|");
  console.log(s.slice(1), s.slice(-2), s.slice(2, 1), s.slice(-100, 100), s.substring(3, 1), s.substring(-1, 2), s.substring(NaN));
  console.log(s.at(0), s.at(-1), s.at(100), s.charAt(0), s.charAt(-1), s.charAt(99), s.charCodeAt(0), s.charCodeAt(99));
  console.log(s.indexOf(""), s.indexOf("", 100), s.indexOf("b"), s.indexOf("b", 2), s.indexOf("abcabcabc"), s.lastIndexOf(""), s.lastIndexOf("c"), s.lastIndexOf("zz"));
  console.log(s.includes(""), s.includes("bc", 2), s.includes("bc", 5), s.startsWith(""), s.startsWith("ab"), s.endsWith("c"), s.endsWith(""));
  console.log(s.split("").join("/"), s.split(",").length, s.split(",", 2).join("+"), s.split("", 0).length);
  console.log(s.padStart(5, "*"), s.padEnd(4), s.repeat(2), s.concat(1, "z", null), s.toUpperCase(), s.replace("b", "B"), s.replaceAll(",", ";"));
}
let built = "";
for (let i = 0; i < 5; ++i) { built += " " + i; }
console.log(built.trim(), built.indexOf("3"), built.slice(1, 4), built.split(" ").join("-"), [...built].length, built.at(-1), built < "  ", built === " 0 1 2 3 4");
const w = "héllo";
console.log(w.includes("é"), w.startsWith("hé"), w.endsWith("lo"), w.split("l").join("|"), [...w].join("."), w.toUpperCase(), w + w);
