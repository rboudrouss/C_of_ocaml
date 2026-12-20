external update_dummy : Obj.t -> Obj.t -> int = "caml_update_dummy"

let f n =
  let a = Obj.repr (ref n) in
  update_dummy a (Obj.repr (ref (n + 1)))

let () =
  print_int (f (Sys.opaque_identity 3));
  print_newline ()
