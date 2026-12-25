// A typed place (argument) takes `2.0`, a whole number spelled as no integer.
function f(n: i32): i32 {
  return n;
}
print_line(`${f(2.0)}`);
