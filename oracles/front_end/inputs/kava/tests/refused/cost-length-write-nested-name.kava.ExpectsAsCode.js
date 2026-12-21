// refused: cost: an array's `length` is written at line 6, so nothing bounds the size it sets by the claim: make a new array instead, `xs.slice(0, k)` (line 6, column 8)
// A nested function's own `rs`, an array it is given, hides the claimed
// function's record `rs`: the `length` it writes is an array's.
function f(rs                 , xs       )                             {
  function g(rs) {
    rs.length = 0;
  }
  g([1, 2]);
  let c      = 0;
  for (const x of xs) ++c;
  return c;
}
           
                                                                 
 
print_line(`${f({ length: 3 }, [1, 2])}`);
