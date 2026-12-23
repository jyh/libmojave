(* For the tests that need a TCP socket on loopback: test_inet,
   test_inet_leak and test_ssl_plain. Some build sandboxes allow only unix
   sockets. opam's sandbox on macOS denies every network operation except
   unix sockets, so binding a socket to 127.0.0.1 fails there with EPERM,
   and these tests cannot run.

   [require name] binds a plain socket to 127.0.0.1, port 0, with the Unix
   library alone, before the test calls libmojave. If the
   environment refuses with EPERM or EACCES, it prints one line,
   "SKIP: <name>: ...", as the test's whole output and exits 0; the test's
   rule passes that line through skip_filter, which shows it on stderr and
   hands the expected file to the comparison. That line on stderr is the only
   sign that the test did not run. Otherwise [require] returns and the test
   runs as written, so a refusal from the library itself still fails the
   test. *)
let require name =
  let refused e =
    Printf.printf "SKIP: %s: this environment refuses a TCP socket on 127.0.0.1 (%s)\n%!"
      name (Unix.error_message e);
    exit 0
  in
  match Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 with
  | exception Unix.Unix_error ((Unix.EPERM | Unix.EACCES) as e, _, _) -> refused e
  | s ->
      (match Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0)) with
       | () -> Unix.close s
       | exception Unix.Unix_error ((Unix.EPERM | Unix.EACCES) as e, _, _) ->
           Unix.close s;
           refused e)
