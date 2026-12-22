(* try Hashtbl.find ... with Not_found, half of the lookups miss *)
let () =
  let h = Hashtbl.create 1000 in
  for i = 0 to 999 do
    Hashtbl.replace h (i * 2) i
  done;
  let s = ref 0 in
  for _ = 1 to 5_000 do
    for i = 0 to 1999 do
      s := (!s + try Hashtbl.find h i with Not_found -> 1) land 0xFFFFFF
    done
  done;
  Printf.printf "%d\n" !s
