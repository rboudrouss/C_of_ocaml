let garbage n = ignore (Sys.opaque_identity (List.init n (fun i -> string_of_int i)))

let () =
  let a = Sys.opaque_identity (Array.make 10 "x") in
  let n = ref 0 in
  for i = 0 to 999 do
    let v = string_of_int i in
    match
      garbage 5;
      if i mod 3 = 0 then raise Not_found;
      a.(i)
    with
    | w -> n := !n + String.length w + String.length v
    | exception (Not_found | Invalid_argument _) -> n := !n + String.length v
  done;
  print_int !n;
  print_newline ()
