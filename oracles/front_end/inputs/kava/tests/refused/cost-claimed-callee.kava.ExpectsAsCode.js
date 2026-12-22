function sum(xs       )                             {
  let s      = 0;
  for (const x of xs) s += x;
  return s;
}

function total(rows       )                               {
  let t      = 0;
  for (const row of rows) t += sum(rows);
  return t;
}

             
                    
 

               
                    
 
