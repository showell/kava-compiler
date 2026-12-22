function consonants(xs) {
  const seen = [];
  for (const x of xs) {
    const vowel = "aeiou".indexOf(x) >= 0 || ["y", "w"].includes(x);
    if (!vowel && seen.indexOf(x) < 0) seen.push(x);
  }
  return seen.length;
}




