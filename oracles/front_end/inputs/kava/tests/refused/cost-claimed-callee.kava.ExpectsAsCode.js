function sum(xs: i64[]): i64 cost linear(xs.length) {
  let s: i64 = 0;
  for (const x of xs) s += x;
  return s;
}

function total(rows: i64[]): i64 cost linear(rows.length) {
  let t: i64 = 0;
  for (const row of rows) t += sum(rows);
  return t;
}

             
                    
 

               
                    
 
