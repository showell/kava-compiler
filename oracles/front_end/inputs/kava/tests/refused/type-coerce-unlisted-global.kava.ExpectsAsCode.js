// refused: type: kava doesn't know `encodeURIComponent`'s types yet: write what it does with the built-ins it knows, or out of typed code (line 3, column 31)
function f(s        )         {
  const z = encodeURIComponent(s);
  return s;
}
print_line(`${f("a b")}`);
