(* fasta (Benchmarks Game) into a buffer, then k-nucleotide frequencies *)
let im = 139968

let ia = 3877

let ic = 29573

let last = ref 42

let random max =
  last := ((!last * ia) + ic) mod im;
  max *. float !last /. float im

let alu =
  "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

let iub =
  [| 'a', 0.27
   ; 'c', 0.12
   ; 'g', 0.12
   ; 't', 0.27
   ; 'B', 0.02
   ; 'D', 0.02
   ; 'H', 0.02
   ; 'K', 0.02
   ; 'M', 0.02
   ; 'N', 0.02
   ; 'R', 0.02
   ; 'S', 0.02
   ; 'V', 0.02
   ; 'W', 0.02
   ; 'Y', 0.02
  |]

let homosapiens =
  [| 'a', 0.3029549426680
   ; 'c', 0.1979883004921
   ; 'g', 0.1975473066391
   ; 't', 0.3015094502008
  |]

let cumulative a =
  let p = ref 0.0 in
  Array.map
    (fun (c, q) ->
      p := !p +. q;
      c, !p)
    a

let width = 60

let repeat b s n =
  let len = String.length s in
  let pos = ref 0 in
  let n = ref n in
  while !n > 0 do
    let l = min width !n in
    for _ = 1 to l do
      Buffer.add_char b s.[!pos];
      pos := (!pos + 1) mod len
    done;
    Buffer.add_char b '\n';
    n := !n - l
  done

let random_seq b table n =
  let table = cumulative table in
  let n = ref n in
  while !n > 0 do
    let l = min width !n in
    for _ = 1 to l do
      let r = random 1.0 in
      let i = ref 0 in
      while r >= snd table.(!i) do
        incr i
      done;
      Buffer.add_char b (fst table.(!i))
    done;
    Buffer.add_char b '\n';
    n := !n - l
  done

let () =
  let n = 1_000_000 in
  let b = Buffer.create (10 * n) in
  repeat b alu (2 * n);
  random_seq b iub (3 * n);
  random_seq b homosapiens (5 * n);
  (* The third sequence, upper case, without newlines *)
  let s = Buffer.contents b in
  let start = String.length s - (5 * n) - (5 * n / width) - 1 in
  let seq = Buffer.create (5 * n) in
  for i = start to String.length s - 1 do
    match s.[i] with
    | '\n' -> ()
    | c -> Buffer.add_char seq (Char.uppercase_ascii c)
  done;
  let seq = Buffer.contents seq in
  let count k =
    let h = Hashtbl.create 4096 in
    for i = 0 to String.length seq - k do
      let key = String.sub seq i k in
      match Hashtbl.find_opt h key with
      | Some r -> incr r
      | None -> Hashtbl.add h key (ref 1)
    done;
    h
  in
  List.iter
    (fun k ->
      let h = count k in
      let l = Hashtbl.fold (fun k v acc -> (k, !v) :: acc) h [] in
      let l =
        List.sort (fun (k1, a) (k2, b) -> if a <> b then compare b a else compare k1 k2) l
      in
      let total = float (String.length seq - k + 1) in
      List.iter (fun (k, v) -> Printf.printf "%s %.3f\n" k (100. *. float v /. total)) l;
      print_newline ())
    [ 1; 2 ];
  List.iter
    (fun s ->
      let h = count (String.length s) in
      Printf.printf "%d\t%s\n" (try !(Hashtbl.find h s) with Not_found -> 0) s)
    [ "GGT"; "GGTA"; "GGTATT"; "GGTATTTTAATT"; "GGTATTTTAATTTATAGT" ]
