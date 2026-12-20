(* Int64 arithmetic: xorshift *)
let () =
  let x = ref 88172645463325252L and acc = ref 0L in
  for _ = 1 to 200_000_000 do
    let v = !x in
    let v = Int64.logxor v (Int64.shift_left v 13) in
    let v = Int64.logxor v (Int64.shift_right_logical v 7) in
    let v = Int64.logxor v (Int64.shift_left v 17) in
    x := v;
    acc := Int64.add !acc (Int64.logand v 0xFFL)
  done;
  Printf.printf "%Ld\n" !acc
