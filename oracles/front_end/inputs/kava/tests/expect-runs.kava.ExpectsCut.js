// kava's test mode runs each `expect` where it is written: one that holds
// prints nothing, one that is false or throws is kept as `expect failed
// (<file>, line <n>): <e>`, and once the top level has run each kept
// failure is printed and the run exits 1. An expect reads the program as
// it stands at its line: `seen` holds three items at the first expect and
// four at the last, and `word` is read before it is handed over.
function count(xs) {
  return xs.length;
}

function first(xs) {
  if (xs.length === 0) throw new Error("no first item");
  return xs[0];
}

function kept(    t) {
  return t.length;
}

let seen = [3, 1, 2];
print_line(`the top level runs around the expects: ${count(seen)}`);

                         
                       
                       
seen.push(4);
                                              

    let word = "ab";
                         
print_line(`handed over: ${kept(    word)}`);
