function countDown(n: i64): i64 cost linear(n) {
  if (n === 0) return 0;
  return 1 + countDown(n - 1);
}

                   
             
 
