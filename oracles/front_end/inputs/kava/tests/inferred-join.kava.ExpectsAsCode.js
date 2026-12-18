// A scalar from a literal still joins a typed scalar of its type, where
// an inferred array never joins a typed array (the near misses,
// refused/inferred-join-*.kava): a string never changes in place.
function pick(word        , c         )         {
  const tmp = "lit";
  const out         = c ? word : tmp;
  let a = word;
  a = tmp;
  const kept         = a;
  const b = word.length > 5 ? word : tmp;
  return out + kept + b;
}
print_line(`${pick("w", false)} ${pick("w", true)}`);
