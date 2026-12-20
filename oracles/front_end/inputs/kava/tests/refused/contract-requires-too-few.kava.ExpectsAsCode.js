// refused: type: `q` takes 2 parameters, and this call passes 1 argument: pass exactly one for each parameter (JavaScript would pass `undefined`) (line 5, column 15)
function q(x     , y     )                      {
  return x % 4;
}
print_line(`${q(5)}`);
