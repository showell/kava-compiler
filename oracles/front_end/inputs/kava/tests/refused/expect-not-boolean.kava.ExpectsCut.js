// refused: type: an `expect` states a boolean, and `twice(2)` is i32: compare it (`===`) (line 3, column 8)
function twice(n     )      { return n + n; }
                
print_line(`${twice(2)}`);
