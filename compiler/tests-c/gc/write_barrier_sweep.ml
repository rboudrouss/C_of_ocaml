(* The write barrier of the generated code (camlc_modify_major) while the
   major GC sweeps before marking (OCaml >= 5.5): old values must not be
   darkened then *)
let fill minor_heap_size =
  Gc.compact ();
  Gc.set { (Gc.get ()) with minor_heap_size };
  let t = Hashtbl.create 1001 in
  for i = 1 to 300_000 do
    Hashtbl.add t i (i, 0)
  done;
  let sum = ref 0 in
  Hashtbl.iter (fun k (a, _) -> sum := (!sum + a + k) land 0xffffff) t;
  Printf.printf "%d %d %d\n%!" minor_heap_size (Hashtbl.length t) !sum

let () = List.iter fill [ 32768; 65536; 131072; 262144; 524288 ]
