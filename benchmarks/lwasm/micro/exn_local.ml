(* raise caught by a handler of the same function *)
let () =
  let c = ref 0 in
  for i = 1 to 100_000_000 do
    try if i land 3 = 0 then raise Exit else incr c with Exit -> c := !c + 2
  done;
  Printf.printf "%d\n" !c
