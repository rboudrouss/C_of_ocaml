(* method calls *)
class counter =
  object
    val mutable n = 0

    method incr k = n <- (n + k) land 0xFFFFFF

    method get = n
  end

let () =
  let cs = Array.init 8 (fun _ -> new counter) in
  for i = 0 to 100_000_000 do
    cs.(i land 7)#incr i
  done;
  Printf.printf "%d\n" (Array.fold_left (fun s c -> s + c#get) 0 cs)
