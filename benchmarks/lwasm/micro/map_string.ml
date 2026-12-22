(* Map.Make (String) *)
module M = Map.Make (String)

let () =
  let n = 300_000 in
  let m = ref M.empty in
  for i = 0 to n - 1 do
    m := M.add (string_of_int (i * 37 mod n)) i !m
  done;
  let s = ref 0 in
  for _ = 1 to 5 do
    for i = 0 to n - 1 do
      match M.find_opt (string_of_int i) !m with
      | Some v -> s := (!s + v) land 0xFFFFFF
      | None -> ()
    done
  done;
  Printf.printf "%d %d\n" (M.cardinal !m) !s
