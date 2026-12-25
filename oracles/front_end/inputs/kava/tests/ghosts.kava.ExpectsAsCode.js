// Ghost state: ghost variables, read only by other ghosts. Strip mode
// deletes every ghost; a checked build keeps them, and a ghost that catches
// the ordinary code out throws.
function fill(n) {
  let balance = 0;
                        
  for (let i = 1; i <= n; ++i) {
    balance += i;
                       
  }
                                                                        
  return balance;
}

// A bug a ghost sees: the balance moves twice.
function fill_twice(n) {
  let balance = 0;
                      
  for (let i = 1; i <= n; ++i) {
    balance += 2 * i;
                     
                                                                        
  }
  return balance;
}

print_line(`${fill(10)}`);
try {
  print_line(`fill_twice passed: ${fill_twice(3)}`);
} catch (e) {
  print_line(`fill_twice threw: ${e.message}`);
}
