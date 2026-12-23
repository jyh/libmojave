(* Lm_channel.select on pipe channels. On Windows, create asks the OS
   whether a descriptor is a pipe (GetNamedPipeInfo) and select then takes
   its pipe branch: PeekNamedPipe for readers, an output thread for a writer
   holding buffered output, and a 50 ms poll until the timeout. On Unix
   every descriptor is selected as a socket, so the same calls take the
   socket branch. Each platform has its own expected file, and Windows has
   one for each thread profile: without system threads the output thread
   cannot start (Lm_thread_pool_null.create raises). One select is called
   from a second thread, which does not hold the lock of Lm_thread_pool: the
   main thread does. The last part has what an output thread can meet: output
   added while it writes, a select that did not start it, a caller that does
   not hold the lock, and a reader that is gone. A watchdog ends the test
   after 20 s, so a hang fails loudly. *)
open Pin
module C = Lm_channel

let () =
  ignore (Thread.create (fun () -> Thread.delay 20.0; print_endline "WATCHDOG: 20 s, stopping"; exit 3) ())

let names l = list (fun c -> C.name c) l
let sel r w e t =
  let r, w, e = C.select r w e t in
  Printf.sprintf "%s %s %s" (names r) (names w) (names e)
let timed f =
  let t0 = Unix.gettimeofday () in
  let x = f () in
  x, Unix.gettimeofday () -. t0

let () =
  let rfd, wfd = Unix.pipe () in
  let r = C.create "r" C.PipeChannel C.InChannel true (Some rfd) in
  let w = C.create "w" C.PipeChannel C.OutChannel true (Some wfd) in
  line "select [r] [] [] 0, nothing written" "" (guard (fun () -> sel [ r ] [] [] 0.0));
  let answer = ref "" in
  Thread.join (Thread.create (fun () -> answer := guard (fun () -> sel [ r ] [] [] 0.1)) ());
  line "select [r] [] [] 0.1 in a second thread, nothing written" "" !answer;
  ignore (Unix.write_substring wfd "x" 0 1);
  line "select [r] [] [] 0, \"x\" in the pipe" "" (guard (fun () -> sel [ r ] [] [] 0.0));
  line "  input_char r" "" (Printf.sprintf "%C" (C.input_char r));
  let s, dt = timed (fun () -> guard (fun () -> sel [ r ] [] [] 0.3)) in
  line "select [r] [] [] 0.3, nothing written" "" (Printf.sprintf "%s, waited >= 0.25 s: %b" s (dt >= 0.25));
  let writer = Thread.create (fun () -> Thread.delay 0.3; ignore (Unix.write_substring wfd "y" 0 1)) () in
  let s, dt = timed (fun () -> guard (fun () -> sel [ r ] [] [] (-1.0))) in
  Thread.join writer;
  line "select [r] [] [] (-1), \"y\" written after 0.3 s" "" (Printf.sprintf "%s, waited >= 0.25 s: %b" s (dt >= 0.25));
  line "  input_char r" "" (Printf.sprintf "%C" (C.input_char r));
  (* The first output thread of all, asked for by a thread that Lm_thread
     does not know: on Windows it cannot start, but its job is in the queue
     and the next output thread takes it too. *)
  let rfd3, wfd3 = Unix.pipe () in
  let w3 = C.create "w" C.PipeChannel C.OutChannel true (Some wfd3) in
  C.set_io_functions w3 (fun _ _ _ -> 0) (Unix.write wfd3);
  C.output_string w3 "abc";
  Thread.join (Thread.create (fun () -> answer := guard (fun () -> sel [] [ w3 ] [] 1.0)) ());
  line "select [] [w] [] 1.0 in a second thread, \"abc\" buffered in w" "" !answer;
  C.flush w3;
  line "  flush w, read the pipe" "" (let b = Bytes.create 9 in str (Bytes.sub_string b 0 (Unix.read rfd3 b 0 9)));
  C.close w3; Unix.close rfd3;
  line "select [] [w] [] 0, w's buffer empty" "" (guard (fun () -> sel [] [ w ] [] 0.0));
  C.output_string w "zz";
  line "select [] [w] [] 0, \"zz\" buffered in w" "" (guard (fun () -> sel [] [ w ] [] 0.0));
  C.flush w;
  line "  after flush w, read the pipe" "" (let b = Bytes.create 2 in str (Bytes.sub_string b 0 (Unix.read rfd b 0 2)));
  C.output_string w "abc";
  line "select [] [w] [] 2.0, \"abc\" buffered in w" "" (guard (fun () -> sel [] [ w ] [] 2.0));
  C.flush w;
  line "  after flush w, read the pipe" "" (let b = Bytes.create 3 in str (Bytes.sub_string b 0 (Unix.read rfd b 0 3)));
  C.output_string w "de";
  line "select [] [w] [] (-1), \"de\" buffered in w" "" (guard (fun () -> sel [] [ w ] [] (-1.0)));
  C.flush w;
  line "  after flush w, read the pipe" "" (let b = Bytes.create 2 in str (Bytes.sub_string b 0 (Unix.read rfd b 0 2)));
  C.close w; C.close r;

  (* The pipe is full, so the output waits; the caller adds more to it. *)
  let rfd, wfd = Unix.pipe () in
  let w = C.create "w" C.PipeChannel C.OutChannel true (Some wfd) in
  let dots = 200_000 in
  let filler = Thread.create (fun () ->
      let b = Bytes.make dots '.' in
      let rec go off = if off < dots then go (off + Unix.write wfd b off (min 4096 (dots - off))) in go 0) () in
  Thread.delay 0.3;
  C.output_string w "AAAA";
  line "select [] [w] [] 0.3, the pipe full, \"AAAA\" buffered in w" "" (guard (fun () -> sel [] [ w ] [] 0.3));
  C.output_string w "BBBB";
  let got = Buffer.create 10 in
  let reader = Thread.create (fun () ->
      let b = Bytes.create 4096 in
      let rec go () = match Unix.read rfd b 0 4096 with
          0 -> ()
        | n -> String.iter (fun c -> if c <> '.' then Buffer.add_char got c) (Bytes.sub_string b 0 n); go ()
        | exception Unix.Unix_error (Unix.EPIPE, _, _) -> () in
      go ()) () in
  C.flush w;
  Thread.join filler;
  C.close w;
  Thread.join reader;
  Unix.close rfd;
  line "  output \"BBBB\", flush w, close w: the reader has, without the dots" "" (str (Buffer.contents got));

  (* A request is left behind by one select, and the next waits for its answer. *)
  let rfd, wfd = Unix.pipe () and rfd2, wfd2 = Unix.pipe () in
  let w = C.create "w" C.PipeChannel C.OutChannel true (Some wfd) in
  let r = C.create "r" C.PipeChannel C.InChannel true (Some rfd2) in
  let peer = Thread.create (fun () ->
      let b = Bytes.create 4 in let n = Unix.read rfd b 0 4 in ignore (Unix.write wfd2 b 0 n)) () in
  C.output_string w "ping";
  line "select [] [w] [] 0, \"ping\" buffered in w" "" (guard (fun () -> sel [] [ w ] [] 0.0));
  line "  select [r] [] [] 2.0, for the answer" "" (guard (fun () -> sel [ r ] [] [] 2.0));
  C.flush w;
  Thread.join peer;
  C.close w; C.close r; Unix.close rfd; Unix.close wfd2;

  (* The caller has released the lock itself, twice on the same channel. The
     channel's own writer releases the lock too, so it has another one. *)
  let rfd, wfd = Unix.pipe () in
  let w = C.create "w" C.PipeChannel C.OutChannel true (Some wfd) in
  C.set_io_functions w (fun _ _ _ -> 0) (Unix.write wfd);
  let free () = Lm_thread_pool.blocking_section (fun () -> guard (fun () -> sel [] [ w ] [] 2.0)) () in
  C.output_string w "one";
  line "select [] [w] [] 2.0, \"one\" buffered in w, the lock released" "" (free ());
  C.output_string w "two";
  line "  the same again with \"two\"" "" (free ());
  C.flush w;
  line "  flush w, read the pipe" "" (let b = Bytes.create 6 in str (Bytes.sub_string b 0 (Unix.read rfd b 0 6)));
  C.close w; Unix.close rfd;

  (* The reader is gone: the error is the next flush's, on Unix select's own. *)
  if Sys.os_type <> "Win32" then Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let rfd, wfd = Unix.pipe () in
  let w = C.create "w" C.PipeChannel C.OutChannel true (Some wfd) in
  Unix.close rfd;
  let unix_error f = match f () with x -> x | exception Unix.Unix_error (_, name, _) -> "Unix_error from " ^ name in
  C.output_string w "abc";
  line "select [] [w] [] (-1), \"abc\" buffered in w, no reader" "" (guard (fun () -> unix_error (fun () -> sel [] [ w ] [] (-1.0))));
  line "  flush w" "" (guard (fun () -> unix_error (fun () -> C.flush w; "()")));
  C.close w;

  (* The writer fails once and then works: the failure is forgotten. *)
  let rfd, wfd = Unix.pipe () in
  let w = C.create "w" C.PipeChannel C.OutChannel true (Some wfd) in
  let broken = ref true in
  C.set_io_functions w (fun _ _ _ -> 0) (fun buf off len ->
      if !broken then raise (Unix.Unix_error (Unix.EIO, "write", "")); Unix.write wfd buf off len);
  C.output_string w "abc";
  line "select [] [w] [] (-1), \"abc\" buffered in w, the writer fails" "" (guard (fun () -> unix_error (fun () -> sel [] [ w ] [] (-1.0))));
  broken := false;
  line "  the writer works again, flush w" "" (guard (fun () -> unix_error (fun () -> C.flush w; "()")));
  C.output_string w "de";
  line "  select [] [w] [] 0, \"de\" buffered in w" "" (guard (fun () -> sel [] [ w ] [] 0.0));
  C.flush w;
  line "  flush w, read the pipe" "" (let b = Bytes.create 5 in str (Bytes.sub_string b 0 (Unix.read rfd b 0 5)));
  C.close w; Unix.close rfd;

  (* No output thread is at work now: select keeps the lock, so a job of the
     pool waits until it is over. Without system threads there is no job. *)
  let rfd, wfd = Unix.pipe () in
  let r = C.create "r" C.PipeChannel C.InChannel true (Some rfd) in
  let ran = ref false in
  (try ignore (Lm_thread_pool.create false (fun () -> ran := true)) with Invalid_argument _ -> ());
  let s = guard (fun () -> sel [ r ] [] [] 0.3) in
  line "select [r] [] [] 0.3, a job of the pool ready to run" "" (Printf.sprintf "%s, the job ran: %b" s !ran);
  C.close r; Unix.close wfd
