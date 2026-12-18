// Arrays of strings: a literal, pushed to, read and compared, written in
// place, walked, joined by `+`, passed and returned, and non-ASCII text.
function joined(words          , gap        )         {
  let s         = "";
  for (let i      = 0; i < words.length; i++) {
    if (i > 0) s = s + gap;
    s = s + words[i];
  }
  return s;
}

function upto(n     )           {
  const out           = [];
  for (let i      = 0; i < n; i++) out.push("w" + i);
  return out;
}

const words           = ["one", "two", "three"];
words.push("four");
words[1] = "TWO";
print_line(`${words.length} ${words[0]} ${words[1]} ${words[3].length}`);
print_line(joined(words, ", "));
print_line(`${words[0] === "one"} ${words[1] === "two"} ${words[2] < words[3]}`);
let n      = 0;
for (const w of words) n = n + w.length;
print_line(`${n}`);
const many           = upto(9);
print_line(`${many.length} ${joined(many, "-")}`);
const odd           = ["é", "日本", "😀", ""];
for (const w of odd) print_line(`${w} ${w.length}`);
