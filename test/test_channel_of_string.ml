(* Lm_channel.of_string channels (row 304): info's id and set_id, and what
   a write does. Such a channel is for input; its writer is null_writer,
   which takes nothing, so each write runs in a forked child that is
   stopped after 2 s, and a call that never returns prints as such. (omake's
   open-in-string returns one of these channels.) Then the same channel with
   a writer of the caller's own that takes at most 3 bytes: it has no output
   buffer, so each output goes to that writer at once, and all of it has to
   arrive. Not on Windows (fork). *)
open Pin
module C = Lm_channel

let in_child what f =
  Printf.printf "%s  = %!" what;
  match Unix.fork () with
  | 0 -> (try f (); print_string "returned" with e -> print_string ("EXN " ^ Printexc.to_string e)); flush stdout; Unix._exit 0
  | pid ->
      let rec wait n =
        match Unix.waitpid [ Unix.WNOHANG ] pid with
        | 0, _ when n > 0 -> Unix.sleepf 0.05; wait (n - 1)
        | 0, _ -> Unix.kill pid Sys.sigkill; ignore (Unix.waitpid [] pid); print_string "did not return within 2 s"
        | _ -> () in
      wait 40;
      print_newline ()

let () =
  let ch = C.of_string "abc\n" in
  let id, _, _, _ = C.info ch in
  line "info id, new" "" (string_of_int id);
  C.set_id ch 42;
  let id, _, _, _ = C.info ch in
  line "info id, after set_id 42" "" (string_of_int id);
  in_child "output_string \"xy\"" (fun () -> C.output_string ch "xy");
  in_child "output_char then flush" (fun () -> C.output_char ch 'x'; C.flush ch);
  in_child "write 2 bytes" (fun () -> print_string (string_of_int (C.write ch (Bytes.of_string "xy") 0 2) ^ " "));
  line "input_line (reading is unaffected)" "" (guard (fun () -> str (C.input_line ch)));
  let own what output =
    in_child ("a writer that takes 3 bytes, " ^ what) (fun () ->
      let wire = Buffer.create 10 in
      let ch = C.of_string "abc\n" in
      C.set_io_functions ch (fun _ _ _ -> 0) (fun buf off len ->
        let n = min 3 len in
        Buffer.add_subbytes wire buf off n;
        n);
      output ch;
      C.flush ch;
      print_string (str (Buffer.contents wire) ^ " ")) in
  own "output_string \"abcdefgh\"" (fun ch -> C.output_string ch "abcdefgh");
  own "output_buffer, 5 bytes from the 2nd" (fun ch -> C.output_buffer ch "abcdefgh" 1 5);
  own "output_char" (fun ch -> C.output_char ch 'x')
