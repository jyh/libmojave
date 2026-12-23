(* skip_filter NAME EXPECTED: the output filter of the tests that call
   Loopback.require, and of test_term_pty. It reads the test's output on
   stdin.

   - Any output other than the SKIP line below is copied to stdout
     unchanged, and dune compares it with EXPECTED as for any test.
   - When the whole output is exactly one line beginning
     "SKIP: NAME: " (the colon included, so "SKIP: test_inet_leak: ..."
     does not skip test_inet), the test could not run here. The filter
     prints that line on stderr and copies EXPECTED to stdout, so the
     comparison passes and the skip is shown in the build log.

   The SKIP line has to name this test. A test that prints anything before
   or after it is not skipped, and its output is compared as usual. *)
let read_all ic =
  let b = Buffer.create 4096 in
  let chunk = Bytes.create 4096 in
  let rec go () =
    let n = input ic chunk 0 4096 in
    if n > 0 then (Buffer.add_subbytes b chunk 0 n; go ())
  in
  go ();
  Buffer.contents b

let () =
  (* Byte for byte, on Windows too, where the standard channels are in text
     mode and would turn CR LF into LF on the way in and LF into CR LF on the
     way out. *)
  set_binary_mode_in stdin true;
  set_binary_mode_out stdout true;
  match Sys.argv with
  | [| _; name; expected |] ->
      let out = read_all stdin in
      let prefix = "SKIP: " ^ name ^ ": " in
      let n = String.length out in
      let skipped =
        String.starts_with ~prefix out
        && n > 0 && out.[n - 1] = '\n'
        && not (String.contains (String.sub out 0 (n - 1)) '\n')
      in
      if skipped then begin
        prerr_string out;
        let ic = open_in_bin expected in
        print_string (read_all ic);
        close_in ic
      end else
        print_string out
  | _ ->
      prerr_endline "usage: skip_filter NAME EXPECTED";
      exit 2
