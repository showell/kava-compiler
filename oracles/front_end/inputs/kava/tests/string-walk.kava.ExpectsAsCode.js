// A loop over a string gives each character as a `string`. The near miss,
// a loop over a string-or-other value, is refused/string-walk-untyped.kava.
function vowels(s        )      {
  let count      = 0;
  for (const c of s) {
    if (isVowel(c)) ++count;
  }
  for (const c of "xyz") count += c.length;
  return count;
}

function isVowel(c        )          {
  return "aeiou".includes(c);
}

print_line(`${vowels("javascript")}`);
