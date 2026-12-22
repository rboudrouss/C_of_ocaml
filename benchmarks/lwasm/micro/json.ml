(* Yojson: build, print and parse a large JSON document *)
let rec make d i =
  if d = 0
  then
    `Assoc
      [ "id", `Int i
      ; "name", `String (Printf.sprintf "item-%d" i)
      ; "v", `Float (float i /. 7.)
      ]
  else
    `Assoc
      [ "level", `Int d
      ; "children", `List (List.init 6 (fun j -> make (d - 1) ((i * 6) + j)))
      ]

let rec sum = function
  | `Int i -> i
  | `Float f -> int_of_float f
  | `String s -> String.length s
  | `Assoc l -> List.fold_left (fun acc (k, v) -> acc + String.length k + sum v) 0 l
  | `List l -> List.fold_left (fun acc v -> acc + sum v) 0 l
  | _ -> 0

let () =
  let t = make 6 0 in
  let total = ref 0 in
  for _ = 1 to 5 do
    let s = Yojson.Safe.to_string t in
    let t' = Yojson.Safe.from_string s in
    total := !total + String.length s + sum t'
  done;
  Printf.printf "%d\n" !total
