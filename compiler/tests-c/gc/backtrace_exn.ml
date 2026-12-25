(* The exception of the last backtrace is a root of the GC: raised again after
   a minor collection moved it, it keeps its backtrace (compiled with -g) *)
exception E of int ref

let origin x = raise (E (ref x))

let again x =
  try origin x
  with e ->
    Gc.minor ();
    raise e

let from_origin bt =
  match Printexc.backtrace_slots bt with
  | None -> true
  | Some slots -> (
      match Printexc.Slot.location slots.(0) with
      | Some l -> l.line_number = 5
      | None -> false)

let () =
  Printexc.record_backtrace true;
  let kept = ref 0 in
  for i = 1 to 1000 do
    try again i
    with E r -> if !r = i && from_origin (Printexc.get_raw_backtrace ()) then incr kept
  done;
  Printf.printf "%d\n" !kept
