// refused: contracts: `byte` is declared twice in one scope, so no one declaration is its binding, so its calls can't be found: give it a name no other function in its scope has (line 4, column 28)
// Two declarations of `byte` in one scope: kava can't say which one a call
// reaches, so the contract is refused rather than found by its name.
function byte(b     )                                  {
  return b;
}

function byte(b     )      {
  return b;
}

print_line(`${byte(7)}`);
