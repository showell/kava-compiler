function label(x: i64): string {
  return `${x}`;
}

function labels(xs: i64[]): string[]                        {
  const out: string[] = []; for (const x of xs) out.push(label(x));
  return out;
}

                
                    
 
