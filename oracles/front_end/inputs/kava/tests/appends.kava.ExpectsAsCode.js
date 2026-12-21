// Owned strings appended in place (js-x86's OwnedLowering.roc), held to
// node through strip mode: appends interleaved with reads of the string,
// its length, its characters and its use as a key; appends past several
// growths; an owned string handed over and given a new value, a literal;
// an owned parameter; `+=`; a piece that is a number; and an index write
// keyed by the owned string, whose key must not change with it.
function keep(    text) {
  return text.length;
}

function grown(    start, n) {
  for (let i = 0; i < n; ++i) start = start + "xy";
  return start;
}

function lengths(table) {
  return Object.keys(table).map((k) => k.length).join(",");
}

function main() {
      let s = "";
  const seen = {};
  const counts = new Map();
  for (let i = 0; i < 300; ++i) {
    s = s + String.fromCharCode(97 + (i % 26));
    if (i % 50 === 0) {
      seen[s] = i;
      counts.set(s.length, s.char_code_at(i));
      print_line(`${i} ${s.length} ${s[0]} ${s[i]} ${s.index_of("z")}`);
    }
  }
  s += 7;
  s += "!";
  print_line(`${s.length} ${s[s.length - 2]} ${s[s.length - 1]} ${"s ends " + s[s.length - 1]}`);
  print_line(`${lengths(seen)}`);
  print_line(`${seen["a"]} ${seen[s] === undefined} ${counts.size}`);
  const literal = "kept";
      let t         = literal;
  t = t + "s";
  print_line(`${literal} ${t}`);
  const n = keep(    s);
  s = "again";
  s = s + "!";
  print_line(`${n} ${s} ${literal}`);
  const g = grown("ab", 3000);
  print_line(`${g.length} ${g.slice(0, 6)} ${g.slice(-4, g.length)}`);
  let sum = 0;
  for (let i = 0; i < g.length; ++i) sum = (sum + g.char_code_at(i) * (i % 7)) % 1000003;
  print_line(`${sum}`);
}

main();
