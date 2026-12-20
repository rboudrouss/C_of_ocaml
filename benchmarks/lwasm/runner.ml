external dls_get : unit -> Obj.t = "%dls_get"

external dls_set : Obj.t -> unit = "caml_domain_dls_set"

let () =
  let dls = dls_get () in
  Callback.register "Printexc.handle_uncaught_exception" (fun exn (_ : bool) ->
      dls_set dls;
      flush_all ();
      prerr_endline ("Fatal error: exception " ^ Printexc.to_string exn);
      exit 2);
  dls_set (Obj.repr [||]);
  Emcc_dynlink.loadfile (Sys.getenv "LWASM_PROGRAM");
  dls_set dls
