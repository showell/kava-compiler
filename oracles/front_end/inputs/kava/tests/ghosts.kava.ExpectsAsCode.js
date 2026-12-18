// Ghost state: a class's ghost fields, read only by other ghosts, and a
// ghost variable. Strip mode deletes every ghost; a checked build keeps
// them, and a ghost that catches the ordinary code out throws.
class Ledger {
                     
                  

  constructor() {
    this.balance = 0;
  }

  post(amount) {
    this.balance += amount;
                               
                          
                                                                                           
  }

  // A bug a ghost sees: the balance moves twice.
  postTwice(amount) {
    this.balance += 2 * amount;
                               
                                                                                           
  }
}

function fill(n) {
  const ledger = new Ledger();
                        
  for (let i = 1; i <= n; i++) {
    ledger.post(i);
                       
  }
                                                                               
  return ledger.balance;
}

print_line(`${fill(10)}`);
const ledger = new Ledger();
ledger.post(5);
try {
  ledger.postTwice(3);
  print_line(`postTwice passed: ${ledger.balance}`);
} catch (e) {
  print_line(`postTwice threw: ${e.message}`);
}
