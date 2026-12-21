// Strings of 2-, 3- and 4-byte UTF-8 (a 4-byte character is a surrogate
// pair, two UTF-16 units) through every string operation wasm compiles,
// with `.length` of each result: the units word a string's maker keeps.
const two: string = "é";
const three: string = "日";
const four: string = "😀";
print_line(`${two} ${two.length} ${three} ${three.length} ${four} ${four.length}`);
print_line(`ñandú ${"ñandú".length} Ελλάδα ${"Ελλάδα".length}`);
print_line(`𝄞𝄢 ${"𝄞𝄢".length} a𐍈b ${"a𐍈b".length}`);

// `+` of two strings, and of a string and a number either way round.
const mixed: string = two + three + four;
print_line(`${mixed} ${mixed.length} ${(four + four).length} ${(mixed + mixed).length}`);
print_line(`${four + 1.5} ${(four + 1.5).length} ${(-0.25 + three).length}`);
print_line(`${("" + four).length} ${(four + "").length} ${("" + "").length}`);

// `+=` in a loop: each round adds a pair, a 3-byte and a 2-byte character.
function grown(rounds: i32): string {
  let s: string = "";
  for (let i: i32 = 0; i < rounds; ++i) {
    s += four;
    s += three + two;
  }
  return s;
}
print_line(`${grown(1)} ${grown(1).length} ${grown(10).length} ${grown(100).length}`);

// Template literals of strings, numbers and booleans around the characters.
const n: i32 = 42;
const flag: boolean = true;
const t: string = `${four}=${n}${two}${flag}${three}`;
print_line(`${t} ${t.length}`);
print_line(`${`${t}${t}`.length} ${`${four}`.length} ${`é${four}日`.length}`);

// Comparisons and `switch` on texts holding the characters.
print_line(`${mixed === two + three + four} ${mixed !== mixed + ""} ${four < "�"}`);
print_line(`${four + "a" > four} ${two <= two + four} ${three >= two}`);
function kind(s: string): string {
  switch (s) {
    case "é": return "two";
    case "日": return "three";
    case "😀": return "four";
  }
  return "other";
}
print_line(`${kind(two)} ${kind(three)} ${kind(four)} ${kind(four + two)} ${kind(four + two).length}`);

// Strings through calls and recursion keep their counts.
function wrapped(s: string, depth: i32): string {
  if (depth === 0) return s;
  return wrapped("[" + s + four + "]", depth - 1);
}
const w: string = wrapped(three, 5);
print_line(`${w} ${w.length}`);

// The tests: a string of only a pair is truthy, the empty string falsy.
if (four) print_line(`a pair is truthy ${four.length}`);
if (!(four + "").length) print_line("never");
print_line(`${("ab" + four + "cd").length + (two + three).length}`);
