// refused: a loop's `cost` isn't enforced yet, so a program can't use it (line 4, column 17)
function f(n     )       {
  let i = 0;
  while (i < n)               {
    i = i + 1;
  }
}
f(3);
