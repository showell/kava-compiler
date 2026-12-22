// A value of no known type may be any iterable, so its items have no type:
// the near miss of string-walk.kava.
function isVowel(c        )          {
  return "aeiou".includes(c);
}
function vowels(s)      {
  let count      = 0;
  for (const c of s) {
    if (isVowel(c)) ++count;
  }
  return count;
}
print_line(`${vowels("java")}`);
