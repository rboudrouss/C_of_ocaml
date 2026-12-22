(* Array.sort with polymorphic compare on (int * string) *)
let () =
  let a =
    Array.init 300_000 (fun i -> i * 37 mod 1000, string_of_int (i * 31 mod 10007))
  in
  let s = ref 0 in
  for r = 1 to 5 do
    let b = Array.copy a in
    Array.sort compare b;
    let x, y = b.(r * 1000) in
    s := !s + x + String.length y
  done;
  Printf.printf "%d\n" !s
