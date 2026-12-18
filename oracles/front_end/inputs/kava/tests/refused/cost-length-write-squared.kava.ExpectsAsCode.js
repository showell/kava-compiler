// refused: cost: the field `length` of `rs`, a { length: i64 }, is written at line 4, and kava refuses every `length` written in a claimed function, so nothing bounds the size it sets by the claim: keep the count in a field of another name, `count` (line 4, column 6)
function main(xs       , k     , rs                 )                             {
  let c      = 0;
  rs.length = xs.length * xs.length;
  for (const x of xs) c++;
  return c;
}

              
                                                                    
 
print_line(`${main([1, 2, 3], 2, { length: 0 })}`);
