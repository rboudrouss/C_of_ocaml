(* Dense float matrices: multiplication and LU decomposition *)
let n = 400

let () =
  let a =
    Array.init n (fun i ->
        Array.init n (fun j -> float (((i * 7) + (j * 3)) mod 17) /. 17.))
  in
  let b =
    Array.init n (fun i ->
        Array.init n (fun j -> float (((i * 5) + (j * 11)) mod 13) /. 13.))
  in
  let c = Array.make_matrix n n 0. in
  for i = 0 to n - 1 do
    let ci = c.(i) and ai = a.(i) in
    for k = 0 to n - 1 do
      let aik = ai.(k) and bk = b.(k) in
      for j = 0 to n - 1 do
        ci.(j) <- ci.(j) +. (aik *. bk.(j))
      done
    done
  done;
  (* LU decomposition of c + n I *)
  for i = 0 to n - 1 do
    c.(i).(i) <- c.(i).(i) +. float n
  done;
  for k = 0 to n - 1 do
    let ck = c.(k) in
    for i = k + 1 to n - 1 do
      let ci = c.(i) in
      let f = ci.(k) /. ck.(k) in
      ci.(k) <- f;
      for j = k + 1 to n - 1 do
        ci.(j) <- ci.(j) -. (f *. ck.(j))
      done
    done
  done;
  let tr = ref 0. in
  for i = 0 to n - 1 do
    tr := !tr +. c.(i).(i)
  done;
  Printf.printf "%.6f\n" !tr
