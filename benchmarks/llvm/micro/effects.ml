(* a generator with effect handlers: 2M perform/continue *)
open Effect
open Effect.Deep
type _ Effect.t += Yield : int -> unit Effect.t
let () =
  let s = ref 0 in
  for _ = 1 to 100 do
    try_with
      (fun () -> for i = 1 to 100_000 do perform (Yield i) done)
      ()
      { effc = (fun (type a) (e : a Effect.t) ->
          match e with
          | Yield i -> Some (fun (k : (a, _) continuation) -> s := (!s + i) land 0xFFFFFF; continue k ())
          | _ -> None) }
  done;
  Printf.printf "%d\n" !s
