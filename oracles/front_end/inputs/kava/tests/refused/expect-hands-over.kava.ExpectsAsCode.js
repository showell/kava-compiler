function kept(own t) {
  return t.length;
}
own let s = "a";
expect kept(    s) === 1;
print_line(`${s}`);
