open Bigarray

let rev a =
  let n = Array1.dim a in
  for i = 0 to (n / 2) - 1 do
    let t = Array1.get a i in
    Array1.set a i (Array1.get a (n - 1 - i));
    Array1.set a (n - 1 - i) t
  done;
  a

let show name a to_s =
  let a = rev a in
  print_string name;
  for i = 0 to Array1.dim a - 1 do
    print_char ' ';
    print_string (to_s (Array1.get a i))
  done;
  print_newline ()

let init kind layout n f =
  let a = Array1.create kind layout n in
  let base = if layout = Obj.magic fortran_layout then 1 else 0 in
  for i = 0 to n - 1 do
    Array1.set a (i + base) (f i)
  done;
  a

let () =
  show "int" (init int c_layout 5 (fun i -> (i * 1000003) - 7)) string_of_int;
  show "int8s" (init int8_signed c_layout 4 (fun i -> (i * 50) - 100)) string_of_int;
  show "int8u" (init int8_unsigned c_layout 4 (fun i -> (i * 70) + 30)) string_of_int;
  show
    "int16s"
    (init int16_signed c_layout 4 (fun i -> (i * 20000) - 30000))
    string_of_int;
  show
    "int16u"
    (init int16_unsigned c_layout 4 (fun i -> (i * 20000) + 5000))
    string_of_int;
  show "char" (init char c_layout 3 (fun i -> Char.chr (97 + i))) (String.make 1);
  show "float64" (init float64 c_layout 3 float_of_int) string_of_float;
  show "int32" (init int32 c_layout 3 (fun i -> Int32.of_int (i - 1))) Int32.to_string;
  let f = Array1.create int fortran_layout 3 in
  for i = 1 to 3 do
    Array1.set f i (i * 10)
  done;
  let get a i = Array1.get a i in
  Printf.printf "fortran %d %d\n" (get f 1) (get f 3);
  let m = Array2.create int c_layout 2 3 in
  let set2 a i j v = Array2.set a i j v in
  let get2 a i j = Array2.get a i j in
  for i = 0 to 1 do
    for j = 0 to 2 do
      set2 m i j ((i * 10) + j)
    done
  done;
  Printf.printf
    "2d %d %d %d %d\n"
    (get2 m 0 0)
    (get2 m 1 2)
    (Array2.dim1 m)
    (Array2.dim2 m);
  let a = init int c_layout 2 Fun.id in
  (try ignore (get a 2) with Invalid_argument s -> print_endline s);
  (try ignore (get a (-1)) with Invalid_argument s -> print_endline s);
  (try Array1.set (Sys.opaque_identity a) 5 0 with Invalid_argument s -> print_endline s);
  (try ignore (get f 0) with Invalid_argument s -> print_endline s);
  let g = genarray_of_array2 m in
  try ignore (get (Obj.magic g) 0) with Invalid_argument s -> print_endline s
