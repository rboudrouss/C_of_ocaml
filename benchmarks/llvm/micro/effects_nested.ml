(* effects forwarded through 5 handlers: 2M reperforms of depth 5 *)
open Effect
open Effect.Deep
type _ Effect.t += Inner : int -> int Effect.t
type _ Effect.t += Other : unit Effect.t
let rec nest d f =
  if d = 0 then f ()
  else
    try_with (fun () -> nest (d - 1) f) ()
      { effc = (fun (type a) (e : a Effect.t) ->
          match e with
          | Other -> Some (fun (k : (a, _) continuation) -> continue k ())
          | _ -> None) }
let () =
  let s = ref 0 in
  for _ = 1 to 20 do
    try_with
      (fun () -> nest 5 (fun () -> for i = 1 to 20_000 do s := (!s + perform (Inner i)) land 0xFFFFFF done))
      ()
      { effc = (fun (type a) (e : a Effect.t) ->
          match e with
          | Inner i -> Some (fun (k : (a, _) continuation) -> continue k (i * 2))
          | _ -> None) }
  done;
  Printf.printf "%d\n" !s
