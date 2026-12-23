(* Lm_termsize and Lm_ncurses on a terminal. Each case opens a
   pseudo-terminal itself (posix_openpt, grantpt, unlockpt, ptsname, through
   test_term_pty_stubs.c), sets its size as stty would (TIOCSWINSZ), and runs
   a child on it, which reads the size back:
     - term_size on the terminal is the size that was set;
     - term_width is the columns, but never under !min_screen_width (40);
     - stdout_width, computed when the module starts, is term_width's;
     - with curses, the screen getmaxyx reports is that size too, and on a
       0 x 0 terminal curses falls back to a size of its own (terminfo's).
   Where Lm_ncurses is not linked its lines are not checked, and the test
   says so on stderr.
   On a pipe (no terminal) term_size fails and term_width keeps the width it
   was given. A terminal of 0 x 0 (what a pseudo-terminal starts as when
   nothing sets it) reads as 0 columns, which means unknown, so term_width
   keeps the width it was given (it gave min_screen_width, 40, until 1.1.2).
   The child's lines come back through the terminal, so only lines starting
   "R " are read. No other program is run. Until 1.1.2 the test ran five by
   name: sh, uname and grep (to choose script's flags), script(1) (which gave
   the child a terminal) and stty (which set its size); opam-repository's CI
   ran 1.1.2's tests on Alpine 3.24 and Fedora 43, 44 and 45 images, where
   script is not found, and the test failed there.
   The terminal is not the child's controlling terminal (script(1) made it
   one). Nothing checked here needs one: the size is read from the
   descriptor (TIOCGWINSZ) and curses works on the descriptors it is given.
   A child that never closes the terminal would leave the test waiting for
   ever, so an alarm ends it after [timeout] seconds, with a message.
   Some build sandboxes refuse a pseudo-terminal: opam's on macOS denies
   writes to every device but /dev/null and /dev/dtracehelper, so
   posix_openpt fails there with EPERM. The test asks for one before it calls
   libmojave, and where the environment refuses with EPERM or EACCES it
   prints one SKIP line as its whole output and exits 0; skip_filter then
   shows that line. The three lines on a pipe are not checked there either.
   Not run on Windows (no pseudo-terminal; Lm_termsize reads the console
   there). *)
open Pin

(* What the child writes where Lm_ncurses is not linked. Only the child can
   tell: curses_enabled is also false where TERM is not set, as in a container,
   and the parent may run there. The child always has a TERM. *)
let no_ncurses = "NO-NCURSES"

let child () =
  let say fmt = Printf.printf ("R " ^^ fmt ^^ "\n%!") in
  let rows, cols = Lm_termsize.term_size Unix.stdout in
  say "size %d x %d" rows cols;
  say "width %d" (Lm_termsize.term_width stdout 80);
  say "stdout_width %d" Lm_termsize.stdout_width;
  if Lm_ncurses.curses_enabled then begin
    Lm_ncurses.initscr ();
    let w = Lm_ncurses.newwin 0 0 0 0 in
    let y, x = Lm_ncurses.getmaxyx w in
    Lm_ncurses.delwin w;
    Lm_ncurses.endwin ();
    if (y, x) = (rows, cols) then say "curses agrees"
    else if rows = 0 && cols = 0 && y > 0 && x > 0 then say "curses falls back to a size"
    else say "curses %d x %d" y x
  end
  else
    (* Not a check: the line keeps the output the same everywhere. The parent
       says so in the log; this process's stderr is the terminal. *)
    (Printf.printf "%s\n%!" no_ncurses;
     say (if rows = 0 && cols = 0 then "curses falls back to a size" else "curses agrees"))

let rec find s p i =
  if i + String.length p > String.length s then None
  else if String.sub s i (String.length p) = p then Some i else find s p (i + 1)

external pty_refused : unit -> string = "lm_test_pty_refused"
external pty_open : unit -> Unix.file_descr * string = "lm_test_pty_open"
external pty_set_size : Unix.file_descr -> int -> int -> unit = "lm_test_pty_set_size"

(* Everything the master gives until no slave descriptor is left: end of file
   on macOS and the BSDs, EIO on Linux. *)
let read_all fd =
  let b = Buffer.create 1024 and chunk = Bytes.create 1024 in
  let rec loop () =
    match Unix.read fd chunk 0 (Bytes.length chunk) with
    | 0 -> ()
    | n -> Buffer.add_subbytes b chunk 0 n; loop ()
    | exception Unix.Unix_error (Unix.EIO, _, _) -> ()
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop () in
  loop ();
  Buffer.contents b

let timeout = 60

(* Whether the log says already that the lines about curses are not checked. *)
let told = ref false

(* The child of the run in progress, so that the alarm can end it. *)
let child_pid = ref 0

let on_alarm _ =
  prerr_endline (Printf.sprintf "test_term_pty: the child did not finish in %d seconds" timeout);
  if !child_pid > 0 then (try Unix.kill !child_pid Sys.sigkill with Unix.Unix_error _ -> ());
  exit 2

(* Run the child on a new pseudo-terminal of that size; its "R " lines, CRs
   removed. *)
let run rows cols =
  let master, name = pty_open () in
  Unix.set_close_on_exec master;
  let slave = Unix.openfile name [ Unix.O_RDWR; Unix.O_NOCTTY; Unix.O_CLOEXEC ] 0 in
  pty_set_size slave rows cols;
  let env = Array.append [| "TERM=xterm" |]
      (Array.of_list (List.filter (fun e -> not (List.exists (fun v -> String.starts_with ~prefix:v e) [ "TERM="; "LINES="; "COLUMNS=" ]))
                      (Array.to_list (Unix.environment ())))) in
  let pid = Unix.create_process_env Sys.executable_name [| Sys.executable_name; "child" |] env slave slave slave in
  child_pid := pid;
  ignore (Unix.alarm timeout);
  Unix.close slave;
  let out = read_all master in
  Unix.close master;
  if not !told && find out no_ncurses 0 <> None then begin
    told := true;
    prerr_endline "test_term_pty: this build has no ncurses; the lines about curses are not checked"
  end;
  let lines =
    List.filter_map (fun l ->
        let l = String.concat "" (String.split_on_char '\r' l) in
        (* curses may leave escape sequences before the line *)
        match find l "R " 0 with
        | Some i -> let l = String.sub l (i + 2) (String.length l - i - 2) in if l = "" then None else Some l
        | None -> None)
      (String.split_on_char '\n' out) in
  let _, st = Unix.waitpid [] pid in
  ignore (Unix.alarm 0);
  child_pid := 0;
  let rc = match st with Unix.WEXITED n -> string_of_int n | _ -> "killed" in
  String.concat "; " lines ^ " (rc " ^ rc ^ ")"

let () =
  if Array.length Sys.argv > 1 && Sys.argv.(1) = "child" then child ()
  else begin
    (match pty_refused () with
     | "" -> ()
     | why ->
         Printf.printf "SKIP: test_term_pty: this environment refuses a pseudo-terminal (%s)\n%!" why;
         exit 0);
    (* The test must run where script(1), stty and sh are missing (as in
       opam-repository's Alpine and Fedora images), so no program is looked
       up by name: PATH names a directory that does not exist. *)
    Unix.putenv "PATH" "/nonexistent/test_term_pty";
    Sys.set_signal Sys.sigalrm (Sys.Signal_handle on_alarm);
    let r, w = Unix.pipe () in
    line "term_size on a pipe" "" (try let a, b = Lm_termsize.term_size w in Printf.sprintf "%d x %d" a b with Failure s -> "Failure " ^ s);
    line "term_width on a pipe" "77" (string_of_int (Lm_termsize.term_width (Unix.out_channel_of_descr w) 77));
    Unix.close r; Unix.close w;
    line "min_screen_width" "" (string_of_int !Lm_termsize.min_screen_width);
    List.iter (fun (rows, cols) -> line "terminal" (Printf.sprintf "%d x %d" rows cols) (run rows cols))
      [ 30, 100; 24, 80; 50, 132; 10, 30; 0, 0 ]
  end
