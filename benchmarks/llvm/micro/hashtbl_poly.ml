(* polymorphic hash and equality on (int * string) keys *)
let () =
  let h = Hashtbl.create 16 in
  for i = 0 to 499_999 do
    Hashtbl.replace h (i mod 1000, string_of_int (i mod 777)) i
  done;
  let s = ref 0 in
  for _ = 1 to 10 do
    for i = 0 to 199_999 do
      match Hashtbl.find_opt h (i mod 1000, string_of_int (i mod 777)) with
      | Some v -> s := (!s + v) land 0xFFFFFF
      | None -> ()
    done
  done;
  Printf.printf "%d %d\n" (Hashtbl.length h) !s
