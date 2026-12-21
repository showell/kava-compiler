// refused: `add` lends its parameter `checksum` for change, and `inout` lends only a variable: copy `ledgers[0]` to a local, write `inout` before the local, and store it back (line 12, column 5)
// An item given where a parameter is `inout`: only a variable is lent for
// change, so the fix copies the item to a local and stores it back, as the
// city port's ledgers do (benchmark_kava_programs/city.kava).
                             

function add(      checksum          , text        )       {
  checksum.sum = checksum.sum + to_i32(text.length);
}

const ledgers             = [{ sum: 7 }];
add(ledgers[0], "harbor");
print_line(`${ledgers[0].sum}`);
