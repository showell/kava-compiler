// A record update, `{ ...a, f: v }`, makes a new record of exactly `a`'s
// type with its new fields (LANGUAGE.md, "Record update"). The bank port's
// ids idiom wrote every field again to change one (kava/tests/bank/ids.kava).
                                                        

function deposited(a         , amount     )          {
  return { ...a, balance: a.balance + amount, deposits: a.deposits + 1 };
}

const opened          = { id: 7, balance: 100, deposits: 0 };
const later          = deposited(deposited(opened, 5), 20);
print_line(`${later.id} ${later.balance} ${later.deposits} ${opened.balance}`);
