                           
function positive(n     )                      {
  return n;
}
function drop(h        )       {
  h.a.pop();
}
function main(xs       )       {
  const holder         = { a: xs };
  if (xs.length >= 1) {
    drop(holder);
    print_line(`${positive(to_i32(xs.length))}`);
  }
}
main([1]);
