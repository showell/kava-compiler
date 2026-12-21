// refused: cost: the field `length` of `rs`, a { length: i64 }, is written at line 3, and kava refuses every `length` written in a claimed function, so nothing bounds the size it sets by the claim: keep the count in a field of another name, `count` (line 3, column 6)
function main(xs       , k     , rs                 )                             {
  rs.length = k;
  let c      = 0;
  for (let i      = 0; i < xs.length; ++i) ++c;
  return c;
}

              
                                                                    
 
print_line(`${main([1, 2, 3], 2, { length: 0 })}`);
