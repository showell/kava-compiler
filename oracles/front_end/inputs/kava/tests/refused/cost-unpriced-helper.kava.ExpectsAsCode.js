function label(x: i64): string {
  return `${x}`;
}

function labels(xs: i64[]): string[] cost linear(xs.length) {
  const out: string[] = []; for (const x of xs) out.push(label(x));
  return out;
}

                
                    
 
