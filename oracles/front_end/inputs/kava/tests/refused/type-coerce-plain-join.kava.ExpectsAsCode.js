// refused: type: `h` is joined, which converts each item to text, but its items aren't numbers, booleans or strings: build the text in a loop (line 4, column 23)
function f(n        )       {
  const h = [[n, 2], [3, 4]];
  print_line(`${h.join(";")}`);
}
f(9);
