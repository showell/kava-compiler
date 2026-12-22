function post(amounts) {
  let balance = 0;
                      
  for (const a of amounts) { balance += a;                   }
  // An ordinary read of the ghost: deleting the ghost would change this.
  print_line(`${total}`);
  return balance;
}
print_line(`${post([1, 2, 3])}`);
