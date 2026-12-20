let niter = 50

let limit = 4.

let () =
  let w = 4000 in
  let h = w in
  let fw = float w and fh = float h in
  let sum = ref 0 in
  for y = 0 to h - 1 do
    let ci = (2. *. float y /. fh) -. 1. in
    for x = 0 to w - 1 do
      let cr = (2. *. float x /. fw) -. 1.5 in
      let zr = ref 0. and zi = ref 0. and tr = ref 0. and ti = ref 0. and i = ref 0 in
      while !i < niter && !tr +. !ti <= limit do
        zi := (2. *. !zr *. !zi) +. ci;
        zr := !tr -. !ti +. cr;
        tr := !zr *. !zr;
        ti := !zi *. !zi;
        incr i
      done;
      if !tr +. !ti <= limit then incr sum
    done
  done;
  Printf.printf "%d\n" !sum
