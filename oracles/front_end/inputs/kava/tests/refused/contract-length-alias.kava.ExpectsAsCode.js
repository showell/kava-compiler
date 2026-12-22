function positive(n     )                      {
  return n;
}
function main(xs       )       {
  const ys        = xs;
  if (xs.length >= 1) {
    ys.pop();
    print_line(`${positive(to_i32(xs.length))}`);
  }
}
main([1]);
