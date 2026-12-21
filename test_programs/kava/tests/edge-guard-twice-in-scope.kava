// Two `half`s in one scope: JavaScript binds the later, and checked mode
// guards the call with the later one's guard (KavaOutput.roc's expects hold
// the wrapper on the checked text).
function half(n: i32): i32 { return n; }
function half(n: i32): i32 { return div_trunc(n, 2); }
function other() { return half(8); }
print_untyped(other());
function print_untyped(...values) {
  print_line(values.join(" "));
}
