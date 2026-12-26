function dedupe(xs: string[]): string[] cost linear(xs.length) {
  const out: string[] = [];
  for (const x of xs) {
    if (!out.includes(x)) out.push(x);
  }
  return out;
}

                
                                        
 
