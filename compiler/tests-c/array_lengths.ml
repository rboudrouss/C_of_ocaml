(* Bound checks: arrays changing from one iteration to the next, and the
   exceptions raised by the checks, inside and outside handlers *)
let opaque = Sys.opaque_identity

let rec grow n a =
  if n = 0
  then a
  else
    let b = Array.make (Array.length a + 1) 0 in
    for i = 0 to Array.length a - 1 do
      b.(i) <- a.(i)
    done;
    b.(Array.length a) <- n;
    grow (n - 1) b

let () =
  let a = grow 10 [||] in
  Printf.printf "grow %d %d %d\n" (Array.length a) a.(0) a.(9)

let rec grow_float n (a : float array) =
  if n = 0
  then a
  else
    let b = Array.make (Array.length a + 1) 0. in
    for i = 0 to Array.length a - 1 do
      b.(i) <- a.(i) *. 2.
    done;
    b.(Array.length a) <- float n;
    grow_float (n - 1) b

let () =
  let a = grow_float 5 [||] in
  Printf.printf "grow_float %d %g %g\n" (Array.length a) a.(0) a.(4)

let () =
  let a = ref [| 1 |] and s = ref 0 in
  for n = 1 to 5 do
    let b = !a in
    s := !s + b.(Array.length b - 1);
    a := Array.make (n + 1) n
  done;
  Printf.printf "loop %d\n" !s

let () =
  let a = ref (opaque [| 1; 2; 3 |]) in
  let s = ref 0 in
  let i = ref 0 in
  while !i < 3 do
    s := !s + !a.(!i);
    if !i = 1 then a := opaque [| 10; 20; 30; 40 |];
    incr i
  done;
  Printf.printf "while %d\n" !s

let get a i = a.(i)

let sum_until a =
  let s = ref 0 in
  (try
     for i = 0 to max_int do
       s := !s + a.(i)
     done
   with Invalid_argument _ -> ());
  !s

let rec sum_rec a i = if i < 0 then 0 else a.(i) + sum_rec a (i - 1)

let () =
  let a = opaque [| 1; 2; 3 |] in
  Printf.printf "until %d\n" (sum_until a);
  (match get a 3 with
  | _ -> print_endline "no exception"
  | exception Invalid_argument s -> Printf.printf "get: %s\n" s);
  (match sum_rec a 5 with
  | _ -> print_endline "no exception"
  | exception Invalid_argument s -> Printf.printf "sum_rec: %s\n" s);
  Printf.printf "sum_rec %d\n" (sum_rec a 2)
