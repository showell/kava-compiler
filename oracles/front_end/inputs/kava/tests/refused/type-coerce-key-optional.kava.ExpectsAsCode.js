// refused: type: `ks` is a computed key, which converts it to a string, but it is number[]: key by a string or an integer (line 3, column 18)
function f(r          , ks          )       {
  print_line(`${r?.[ks]}`);
}
f([5, 6], [1]);
