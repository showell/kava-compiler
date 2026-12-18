// A program's examples beside its code, as Roc's `expect`s: strip and
// checked modes erase each `expect`, its line kept, so the program prints
// what it prints without them. One wraps an i32 sum, whose trap goes with it.
function square(n     )      {
  return n * n;
}

function label(n     )         {
  return n % 2 === 0 ? "even" : "odd";
}

                       
                          
                                                            

const total      = square(4) + 1;
print_line(`${total} ${label(total)}`);
                    
// An expect may take several lines; one inside brackets may start with
// `(`, `[` or `-`, as only a line outside them joins the one before.
              
                    
                   
            
