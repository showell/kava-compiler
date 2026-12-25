function consonants(xs: string[]): i64                        {
  const seen: string[] = [];
  for (const x of xs) {
    const vowel = "aeiou".index_of(x) >= 0 || ["y", "w"].includes(x);
    if (!vowel && seen.index_of(x) < 0) seen.push(x);
  }
  return seen.length;
}

                    
                                        
 
