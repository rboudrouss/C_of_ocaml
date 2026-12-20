external update_dummy : Obj.t -> Obj.t -> int = "caml_update_dummy"

let f n =
  let a = Obj.repr (Array.make 1 0) in
  update_dummy a (Obj.repr (Array.make 1 n))

let () =
  print_int (f (Sys.opaque_identity 3));
  print_newline ()
