// Strings through calls: passed, returned, built by recursion, a string
// and a number side by side as parameters, and a string kept in a variable
// between calls.
function greet(name        )         {
  return "hello, " + name;
}
function twice(s        )         {
  return s + s;
}
function repeat(s        , n     )         {
  if (n <= 0) return "";
  return s + repeat(s, n - 1);
}
function shout(s        , n     )         {
  let out         = s;
  for (let i      = 0; i < n; ++i) out += "!";
  return out;
}
function longer(a        , b        )         {
  return a.length >= b.length ? a : b;
}
function countdown(n     )         {
  if (n === 0) return "go";
  return n + " " + countdown(n - 1);
}
let w         = greet("wasm");
print_line(`${w} ${w.length}`);
print_line(`${twice("ab")} ${twice("")} ${twice("é")}`);
print_line(`${repeat("xy", 5)} ${repeat("z", 0).length}`);
print_line(shout(greet("node"), 3));
print_line(`${longer("short", "longest")} ${longer("", "a")} ${longer("ü", "ab")}`);
let acc         = "";
for (let i      = 0; i < 4; ++i) acc = twice(acc + i);
print_line(`${acc} ${acc.length}`);
print_line(`${countdown(5)} ${greet(twice("😀")).length}`);
