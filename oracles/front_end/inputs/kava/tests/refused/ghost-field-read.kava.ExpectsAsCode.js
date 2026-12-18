// refused: ordinary code may not read the ghost field `total` (line 10, column 22)
class Ledger {
                  
  constructor() { this.balance = 0; }
  post(amount) { this.balance += amount;                             }
}
const ledger = new Ledger();
ledger.post(3);
// Ordinary code reading a ghost field: stripped, it would print undefined.
print_line(`${ledger.total}`);
