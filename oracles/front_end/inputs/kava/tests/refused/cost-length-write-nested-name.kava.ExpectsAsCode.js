// A nested function's own `rs`, an array it is given, hides the claimed
// function's record `rs`: the `length` it writes is an array's.
function f(rs: { length: i64 }, xs: i64[]): i64                        {
  function g(rs) {
    rs.length = 0;
  }
  g([1, 2]);
  let c: i64 = 0;
  for (const x of xs) ++c;
  return c;
}
           
                                   
 
print_line(`${f({ length: 3 }, [1, 2])}`);
