(* short-lived allocation: List.init, map, filter, fold *)
let () =
  let s = ref 0 in
  for r = 1 to 2000 do
    let l = List.init 10_000 (fun i -> i + r) in
    let l = List.map (fun x -> x * 3) l in
    let l = List.filter (fun x -> x land 1 = 0) l in
    s := (!s + List.fold_left ( + ) 0 l) land 0xFFFFFF
  done;
  Printf.printf "%d\n" !s
