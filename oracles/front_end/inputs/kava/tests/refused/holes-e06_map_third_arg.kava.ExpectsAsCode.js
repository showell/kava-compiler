// refused: type: `arr` would be the string[] itself, which untyped code could change: name the array (line 4, column 9)
function g()      {
  const xs           = ["a"];
  xs.map((v, i, arr) => {
    arr[4] = "b";
    return v;
  });
  return xs.length;
}
print_line(`${g()}`);
