(* calls of unknown functions, partial applications *)
let () =
  let fs = Array.init 16 (fun k a b -> (a * k) + b) in
  let s = ref 0 in
  for i = 0 to 100_000_000 do
    let p = fs.(i land 15) i in
    s := p !s land 0xFFFFFF
  done;
  Printf.printf "%d\n" !s
