function q(x     )                      {
  return x % 4;
}
function m(n     , g = (n = -1))                      {
  return q(n);
}
print_line(`${m(6)}`);
