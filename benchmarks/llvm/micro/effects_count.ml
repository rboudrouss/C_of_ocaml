(* a handler resuming in non-tail position: 10M ticks counted on return *)
open Effect
open Effect.Deep
type _ Effect.t += Tick : unit Effect.t
let () =
  let s = ref 0 in
  for _ = 1 to 100 do
    s :=
      !s
      + match_with
          (fun () -> for _ = 1 to 100_000 do perform Tick done; 0)
          ()
          { retc = (fun x -> x)
          ; exnc = raise
          ; effc = (fun (type a) (e : a Effect.t) ->
              match e with
              | Tick -> Some (fun (k : (a, _) continuation) -> 1 + continue k ())
              | _ -> None) }
  done;
  Printf.printf "%d\n" !s
