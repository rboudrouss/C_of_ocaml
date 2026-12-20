(* young values stored into a large old array: write barrier, promotion *)
let () =
  let n = 1_000_000 in
  let a = Array.make n [] in
  for r = 1 to 30 do
    for i = 0 to n - 1 do
      a.(i) <- (i + r) :: (if r land 3 = 0 then [] else a.(i))
    done
  done;
  let s = ref 0 in
  Array.iter (fun l -> s := (!s + List.length l + List.hd l) land 0xFFFFFF) a;
  Printf.printf "%d\n" !s
