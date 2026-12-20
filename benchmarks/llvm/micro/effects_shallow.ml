(* a generator with shallow handlers: 5M yields *)
open Effect
open Effect.Shallow
type _ Effect.t += Yield : int -> unit Effect.t
let () =
  let s = ref 0 in
  for _ = 1 to 50 do
    let rec loop k =
      continue_with k ()
        { retc = (fun () -> ())
        ; exnc = raise
        ; effc = (fun (type a) (e : a Effect.t) ->
            match e with
            | Yield i -> Some (fun (k : (a, _) continuation) -> s := (!s + i) land 0xFFFFFF; loop k)
            | _ -> None) }
    in
    loop (fiber (fun () -> for i = 1 to 100_000 do perform (Yield i) done))
  done;
  Printf.printf "%d\n" !s
