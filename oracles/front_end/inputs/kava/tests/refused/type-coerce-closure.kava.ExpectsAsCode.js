function f(xs            )       {
  const g = () => {
    print_line(`${"row " + xs}`);
  };
  g();
}
f([[1, 2], [3]]);
