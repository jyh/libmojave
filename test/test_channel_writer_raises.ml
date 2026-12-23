(* Lm_channel.select on a pipe channel whose writer raises, with system
   threads (2026-12-22). select starts an output thread for the buffered
   output, and the thread meets the exception. The channel has to count as
   ready then, so that the next flush raises it to the caller: a select with
   no limit did not return when the exception was not a Unix_error. A channel
   with no descriptor stays a pipe channel on every platform, so this runs on
   Unix too. A watchdog ends the test after 10 s. *)
open Pin
module C = Lm_channel

let () =
  ignore (Thread.create (fun () -> Thread.delay 10.0; print_endline "WATCHDOG: 10 s, stopping"; exit 3) ())

let () =
  List.iter (fun (what, exn) ->
    let raises = ref true and wire = Buffer.create 10 in
    (* a new channel for each select: after the first one it counts as ready *)
    let made () =
      let c = C.create "p" C.PipeChannel C.OutChannel true None in
      C.set_io_functions c (fun _ _ _ -> 0) (fun buf off len ->
        if !raises then raise exn; Buffer.add_subbytes wire buf off len; len);
      C.output_string c "abc"; c in
    let ready c limit = guard (fun () -> let _, w, _ = C.select [] [ c ] [] limit in string_of_int (List.length w) ^ " ready") in
    line ("the writer raises " ^ what ^ ", select with a limit of 2 s") "" (ready (made ()) 2.0);
    let c = made () in
    line "  select with no limit" "" (ready c (-1.0));
    line "  flush" "" (guard (fun () -> C.flush c; "()"));
    raises := false;
    line "  the writer takes it now, flush" "" (guard (fun () -> C.flush c; Buffer.contents wire)))
    [ "a Unix_error", Unix.Unix_error (Unix.ENOSPC, "write", ""); "Failure", Failure "no room" ]
