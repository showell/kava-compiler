// own and lent at run time. A use after a hand-over in another block is
// not seen statically (kava/tests/refused/ holds the ones that are), so a
// checked build's poison meets it; a write to a lent value throws (a write
// through a `lent` parameter is refused statically: refused/lent-changed.kava).
function attempt(what, run) {
  try {
    print_line(`${what} gave ${run()}`);
  } catch (e) {
    print_line(`${what} threw: ${e.message}`);
  }
}

function keep(    xs) {
  return xs.length;
}

function sum(     xs) {
  let s = 0;
  for (const x of xs) s += x;
  return s;
}

function sneaky(xs) {
  xs.push(99);
  return xs.length;
}

function rename(person) {
  person.name = "someone else";
  return person.name.length;
}

function count(     m) {
  return m.get("a") + m.size;
}

function grow(m) {
  m.set("b", 2);
  return m.size;
}

let items = [1, 2, 3];
let handed = false;
if (items.length > 2) {
  keep(    items);
  handed = true;
}
attempt("use after hand-over", () => items.length);
attempt("printing it", () => typeof items);
items = [4, 5];
attempt("a new value", () => items.length);
attempt("lent reads", () => sum(     items));
const spare = [1];
attempt("lent array written", () => sneaky(     spare));
attempt("lent argument written", () => grow(     new Map([["a", 1]])));
const ada = { name: "ada" };
attempt("lent nested write", () => rename(     ada));
attempt("lent map read", () => count(new Map([["a", 1]])));
print_line(`${handed} ${items}`);
