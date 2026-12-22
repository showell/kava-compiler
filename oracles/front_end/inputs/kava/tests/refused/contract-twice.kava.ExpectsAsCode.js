// Two declarations of `byte` in one scope: kava can't say which one a call
// reaches, so the contract is refused rather than found by its name.
function byte(b     )                                  {
  return b;
}

function byte(b     )      {
  return b;
}

print_line(`${byte(7)}`);
