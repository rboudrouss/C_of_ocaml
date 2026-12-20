(* 2M short-lived fibers, each performing one effect *)
open Effect
open Effect.Deep
type _ Effect.t += Get : int Effect.t
let () =
  let s = ref 0 in
  for i = 1 to 2_000_000 do
    s :=
      (!s
      + try_with
          (fun () -> perform Get + 1)
          ()
          { effc = (fun (type a) (e : a Effect.t) ->
              match e with
              | Get -> Some (fun (k : (a, _) continuation) -> continue k (i land 7))
              | _ -> None) })
      land 0xFFFFFF
  done;
  Printf.printf "%d\n" !s
