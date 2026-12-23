(* skip_filter (the filter of the loopback tests and of test_term_pty) on
   chosen outputs: only an output that is exactly one line
   "SKIP: <this test>: ..." is turned into
   the expected file (and shown on stderr); every other output passes
   through unchanged, so it is compared as usual. Run with the filter's path
   and an expected file as arguments. Not on Windows (it spawns the filter
   through files; the filter's logic is the same there). *)
open Pin

let read_file f =
  let ic = open_in_bin f in
  let s = really_input_string ic (in_channel_length ic) in
  close_in ic; s

let write_file f s =
  let oc = open_out_bin f in
  output_string oc s; close_out oc

let run exe args input =
  let fin = Filename.temp_file "skip_filter" ".in"
  and fout = Filename.temp_file "skip_filter" ".out"
  and ferr = Filename.temp_file "skip_filter" ".err" in
  write_file fin input;
  let fd f flags = Unix.openfile f flags 0o600 in
  let i = fd fin [Unix.O_RDONLY] and o = fd fout [Unix.O_WRONLY; Unix.O_TRUNC]
  and e = fd ferr [Unix.O_WRONLY; Unix.O_TRUNC] in
  let pid = Unix.create_process exe (Array.of_list (exe :: args)) i o e in
  List.iter Unix.close [i; o; e];
  let rc = match snd (Unix.waitpid [] pid) with Unix.WEXITED n -> n | _ -> -1 in
  let out = read_file fout and err = read_file ferr in
  List.iter Sys.remove [fin; fout; ferr];
  rc, out, err

let () =
  match Sys.argv with
  | [| _; exe; expected_file |] ->
      (* dune passes a bare file name, which create_process would look up
         in PATH *)
      let exe = if Filename.is_implicit exe then Filename.concat Filename.current_dir_name exe else exe in
      let expected = read_file expected_file in
      let case name input =
        let rc, out, err = run exe ["test_inet"; expected_file] input in
        line name ""
          (if rc = 0 && out = expected && err = input && input <> expected then
             "SKIPPED (stdout = the expected file, stderr = the input)"
           else if rc = 0 && out = input && err = "" then "PASSED THROUGH"
           else Printf.sprintf "OTHER rc=%d out=%d bytes err=%d bytes" rc
               (String.length out) (String.length err))
      in
      case "the SKIP line, naming this test" "SKIP: test_inet: reason\n";
      case "a SKIP line naming another test" "SKIP: test_ssl_plain: reason\n";
      case "the SKIP line, then another line" "SKIP: test_inet: reason\nmore\n";
      case "the SKIP line with no final newline" "SKIP: test_inet: reason";
      case "a line, then the SKIP line" "x\nSKIP: test_inet: reason\n";
      case "SKIP with no test name" "SKIP: reason\n";
      case "a SKIP line naming a test whose name begins with this one"
        "SKIP: test_inet_leak: reason\n";
      case "the SKIP line with an empty reason" "SKIP: test_inet: \n";
      case "more than 4096 bytes" (String.make 5000 'x' ^ "\n");
      case "the expected output itself" expected;
      case "no output" "";
      let rc, _, _ = run exe [] "" in
      line "no arguments: exit code" "" (string_of_int rc)
  | _ -> prerr_endline "usage: test_skip_filter SKIP_FILTER EXPECTED"; exit 2
