// An expect only reads: each here reads a value that the refused
// programs beside it (kava/tests/refused/expect-*.kava) write.
function kept(    t) {
  return t.length;
}

function measured(xs) {
  return xs.length;
}

let x      = 1;
let total      = 0;
let n      = 1;
    let s = "a";
let xs = [1, 2];
const m = new Map();
m.set("a", 1);

                   
                       
                   
                      
                          
                                           
                        
print_untyped(x, total, n, kept(    s), xs.length, m.size);
function print_untyped(...values) {
  print_line(values.join(" "));
}
