(* Digits of pi with zarith (spigot algorithm, as in the benchmarks game):
   the time is spent in GMP, through zarith's C stubs. *)

let n = 10_000

let () =
  let open Z in
  let q = ref one and r = ref zero and t = ref one and k = ref zero in
  let buf = Buffer.create n and i = ref 0 in
  let extract d = div (add (mul !q d) !r) !t in
  while !i < n do
    k := succ !k;
    let k2 = add (mul ~$2 !k) one in
    r := mul (add (mul ~$2 !q) !r) k2;
    q := mul !q !k;
    t := mul !t k2;
    if leq !q !r
    then begin
      let d = extract ~$3 in
      if equal d (extract ~$4)
      then begin
        Buffer.add_string buf (to_string d);
        incr i;
        r := mul ~$10 (sub !r (mul d !t));
        q := mul ~$10 !q
      end
    end
  done;
  print_endline (Digest.to_hex (Digest.string (Buffer.contents buf)))
