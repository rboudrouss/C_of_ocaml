(* a handler installed around a call that never raises *)
let f x = if x < 0 then raise Exit else x land 7

let () =
  let s = ref 0 in
  for i = 0 to 50_000_000 do
    s := !s + try f i with Exit -> 0
  done;
  Printf.printf "%d\n" !s
