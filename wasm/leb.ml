let continuation_bit = 0x80

let write_unsigned buffer value =
  let rest = ref value in
  let more = ref true in
  while !more do
    let low = Int64.to_int (Int64.logand !rest 0x7FL) in
    rest := Int64.shift_right_logical !rest 7;
    if Int64.equal !rest 0L then begin
      Buffer.add_char buffer (Char.unsafe_chr low);
      more := false
    end else Buffer.add_char buffer (Char.unsafe_chr (low lor continuation_bit))
  done

let write_signed buffer value =
  let rest = ref value in
  let more = ref true in
  while !more do
    let low = Int64.to_int (Int64.logand !rest 0x7FL) in
    rest := Int64.shift_right !rest 7;
    let sign_bit = low land 0x40 in
    let is_last : bool = (Int64.equal !rest 0L && sign_bit = 0) || (Int64.equal !rest (-1L) && sign_bit <> 0) in
    if is_last then begin
      Buffer.add_char buffer (Char.unsafe_chr low);
      more := false
    end else Buffer.add_char buffer (Char.unsafe_chr (low lor continuation_bit))
  done

let write_unsigned_int buffer value =
  if value < 0 then invalid_arg (Printf.sprintf "Leb.write_unsigned_int: %d is negative" value);
  let rest = ref value in
  let more = ref true in
  while !more do
    let low = !rest land 0x7F in
    rest := !rest lsr 7;
    if !rest = 0 then begin
      Buffer.add_char buffer (Char.unsafe_chr low);
      more := false
    end else Buffer.add_char buffer (Char.unsafe_chr (low lor continuation_bit))
  done
