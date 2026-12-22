(* Printf.sprintf, Buffer, string_of_int *)
let () =
  let b = Buffer.create 1024 in
  let tot = ref 0 in
  for i = 0 to 2_000_000 do
    Buffer.add_string b (Printf.sprintf "%d:%s;" i (string_of_int (i * 3)));
    if Buffer.length b > 65536
    then begin
      tot := (!tot + Hashtbl.hash (Buffer.contents b)) land 0xFFFFFF;
      Buffer.clear b
    end
  done;
  Printf.printf "%d\n" !tot
