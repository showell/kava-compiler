function at(r       , i     )      {
  return r?.[i];
}
print_line(`${at([4, 5, 6], 2)}`);
print_line(`${at([4, 5, 6], 9)}`);
