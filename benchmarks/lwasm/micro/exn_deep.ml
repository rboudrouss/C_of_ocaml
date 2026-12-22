(* raise through 20 frames *)
exception E of int

let rec down d x =
  if d = 0 then if x land 1 = 0 then raise (E x) else x else 1 + down (d - 1) x

let () =
  let s = ref 0 in
  for i = 1 to 10_000_000 do
    s := (!s + try down 20 i with E x -> x) land 0xFFFFFF
  done;
  Printf.printf "%d\n" !s
