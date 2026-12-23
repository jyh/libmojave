(* Lm_channel: output that is added while an earlier write is pending
   (2026-12-22). A flush can stop part of the way: the writer takes fewer
   bytes than it was given, or refuses with EAGAIN. What the caller adds
   before the rest is written has to arrive too, once and in order. First
   some fixed cases, then 400 random sequences of output_char,
   output_string, output_buffer and flush through a writer that takes a
   random part of each request and refuses some of them during a flush,
   checked against a model: a Buffer with all the output. A text channel
   writes "\r\n" for "\n" on Windows, where its write buffer is a second
   one; the model does the same. The writer is a function in every case, so
   all platforms share one expected file. *)
open Pin
module C = Lm_channel

let refused = Unix.Unix_error (Unix.EAGAIN, "write", "")
let try_flush c = match C.flush c with () -> "()" | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> "refused"

let on_wire binary s =
  if binary || Sys.os_type <> "Win32" then s
  else String.concat "\r\n" (String.split_on_char '\n' s)

(* A channel whose writer is given by [take]: how many of the len bytes. *)
let channel binary take =
  let wire = Buffer.create 100 in
  let write buf off len =
    if len <= 0 || off < 0 || off + len > Bytes.length buf then failwith "writer called with a bad range";
    let n = take len in
    Buffer.add_subbytes wire buf off n;
    n in
  let c = C.create "c" C.FileChannel C.OutChannel binary None in
  C.set_io_functions c (fun _ _ _ -> 0) write;
  c, wire

(* The writer's answers in turn: `N takes at most N bytes, `No refuses. After the last it takes everything. *)
let script l =
  let l = ref l in
  fun len ->
    match !l with
    | [] -> len
    | `N n :: r -> l := r; min n len
    | `No :: r -> l := r; raise refused

let fixed name binary answers =
  let c, wire = channel binary (script answers) in
  C.output_string c "ab\ndef";
  let first = try_flush c in
  C.output_string c "GH\nI";
  let second = try_flush c in
  let third = try_flush c in
  let whole = Buffer.contents wire = on_wire binary "ab\ndefGH\nI" in
  line name "" (Printf.sprintf "%s, %s, %s; all of it arrived: %b; loc line %s" first second third whole
    (let _, l1, _, _, _ = Lm_location.dest_loc (C.loc c) in string_of_int l1))

let () =
  List.iter (fun (kind, binary) ->
    fixed (kind ^ ": nothing refused") binary [];
    fixed (kind ^ ": refused at once, then more output") binary [ `No ];
    fixed (kind ^ ": refused after 3 bytes, then more output") binary [ `N 3; `No ];
    fixed (kind ^ ": refused after 3 and after 2 more") binary [ `N 3; `No; `N 2; `No ];
    fixed (kind ^ ": one byte at a time") binary (List.init 40 (fun _ -> `N 1)))
    [ "binary", true; "text", false ]

(* tell counts what is written and what still waits. *)
let () =
  let name = Filename.temp_file "late" ".out" in
  let fd = Unix.openfile name [ Unix.O_WRONLY; Unix.O_TRUNC ] 0o600 in
  let c = C.create name C.FileChannel C.OutChannel true (Some fd) in
  let take = script [ `N 3; `No ] in
  C.set_io_functions c (fun _ _ _ -> 0) (fun buf off len -> Unix.write fd buf off (take len));
  C.output_string c "abcdef";
  let tell what = line ("tell, " ^ what) "" (string_of_int (C.tell c)) in
  tell "6 bytes buffered";
  ignore (try_flush c);
  tell "3 of them written, 3 refused";
  C.output_string c "GH";
  tell "2 more buffered";
  ignore (try_flush c);
  tell "all written";
  C.close c;
  Unix.unlink name

(* The model. *)
let state = ref 97531
let next () = state := (!state * 1103515245 + 12345) land 0x7fffffff; !state lsr 8
let pick n = next () mod n
let text n = String.init n (fun _ -> match pick 9 with 0 -> '\n' | _ -> Char.chr (97 + pick 26))

let is_prefix p s = String.length p <= String.length s && String.sub s 0 (String.length p) = p

let run binary =
  let flushing = ref false and refusals = ref 0 and late = ref 0 and pending = ref false in
  let take len =
    if !flushing && pick 3 = 0 then (incr refusals; raise refused);
    if pick 2 = 0 then len else 1 + pick len in
  let c, wire = channel binary take in
  let sent = Buffer.create 100 and good = ref true in
  let check () =
    let s = Buffer.contents sent in
    if not (is_prefix (Buffer.contents wire) (on_wire binary s)) then good := false;
    let lines = List.length (String.split_on_char '\n' s) in
    let _, l1, _, _, _ = Lm_location.dest_loc (C.loc c) in
    if l1 <> lines then good := false in
  let output s f = if !pending then incr late; Buffer.add_string sent s; f () in
  for _ = 1 to 15 do
    (match pick 5 with
     | 0 -> let s = text 1 in output s (fun () -> C.output_char c s.[0])
     | 1 -> let s = text (pick 40) in output s (fun () -> C.output_string c s)
     | 2 -> let s = text (pick 6000) in output s (fun () -> C.output_string c s)
     | 3 -> let s = text (10 + pick 40) in
            let off = pick 5 and len = pick 6 in
            output (String.sub s off len) (fun () -> C.output_buffer c s off len)
     | _ -> flushing := true; pending := try_flush c <> "()"; flushing := false);
    check ()
  done;
  C.flush c;
  check ();
  !good && Buffer.contents wire = on_wire binary (Buffer.contents sent), !refusals, !late

let () =
  List.iter (fun (kind, binary) ->
    let ok = ref 0 and refusals = ref 0 and late = ref 0 in
    for _ = 1 to 200 do
      let good, r, l = run binary in
      if good then incr ok; refusals := !refusals + r; late := !late + l
    done;
    (* Not the counts: they depend on the length on the wire, which is another one on Windows. *)
    line (kind ^ ": 200 random sequences, each equal to the model") "" (Printf.sprintf "%b (more than 100 refusals: %b, more than 100 outputs after one: %b)"
      (!ok = 200) (!refusals > 100) (!late > 100)))
    [ "binary", true; "text", false ]

(* An output that finds the buffer full flushes it, and the flush can be
   refused. The caller tries the same output again until it is not. An
   output that is not longer than the buffer (4096 bytes) is taken whole or
   not at all, so each one arrives once. 200 random sequences. *)
let () =
  let good = ref 0 and again = ref 0 in
  for _ = 1 to 200 do
    let binary = pick 2 = 0 in
    let c, wire = channel binary (fun len -> match pick 3 with 0 -> raise refused | 1 -> 1 + pick len | _ -> len) in
    let all = Buffer.create 100 in
    let rec insist n f = match f () with
      | () -> ()
      | exception Unix.Unix_error (Unix.EAGAIN, _, _) when n > 0 -> incr again; insist (n - 1) f in
    for _ = 1 to 12 do
      let s = String.init (if pick 4 = 0 then 4090 + pick 7 else pick 3000) (fun i -> if i mod 61 = 7 then '\n' else Char.chr (97 + pick 26)) in
      Buffer.add_string all s;
      if pick 2 = 0 then insist 200 (fun () -> C.output_string c s)
      else insist 200 (fun () -> C.output_buffer c ("<<" ^ s ^ ">") 2 (String.length s));
      Buffer.add_char all '.';
      insist 200 (fun () -> C.output_char c '.')
    done;
    insist 200 (fun () -> C.flush c);
    if Buffer.contents wire = on_wire binary (Buffer.contents all) then incr good
  done;
  line "200 random sequences, a refused output tried again" ""
    (Printf.sprintf "each arrived once: %b; at least 200 were refused: %b" (!good = 200) (!again >= 200))

(* A longer output can be taken in part; what is taken is not lost. *)
let () =
  List.iter (fun (what, before) ->
    let c, wire = channel true (script [ `No ]) in
    C.output_string c before;
    let s = String.init 5000 (fun i -> Char.chr (33 + i mod 90)) in
    let first = match C.output_string c s with () -> "()" | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> "refused" in
    C.flush c;
    let n = Buffer.length wire in
    line ("output_string of 5000 bytes" ^ what ^ ", refused once, then flush") ""
      (Printf.sprintf "%s; %d bytes arrive, the first ones: %b" first n (Buffer.contents wire = String.sub (before ^ s) 0 n)))
    [ "", ""; " after 3 others", "abc" ]

(* A range outside the string is refused before the buffer is flushed for it. *)
let () =
  let c, wire = channel true (script []) in
  C.output_string c "waiting";
  let r = guard (fun () -> C.output_buffer c "xyz" 0 4093; "()") in
  line "output_buffer of 4093 bytes of a string of 3" "" (Printf.sprintf "%s; %d bytes were written" r (Buffer.length wire))

(* A create_string channel grows where another one flushes. *)
let () =
  let c = C.create_string () in
  let parts = List.init 6 (fun i -> String.make 3000 (Char.chr (97 + i))) in
  List.iter (C.output_string c) parts;
  line "create_string, 6 outputs of 3000 bytes" ""
    (Printf.sprintf "all of it: %b" (C.to_string c = String.concat "" parts))

(* close when the flush raises: the descriptor is closed in each case; a
   Unix_error is ignored and any other exception is raised, also when the
   descriptor can not be closed. *)
let () =
  List.iter (fun (what, exn, gone) ->
    let name = Filename.temp_file "late" ".out" in
    let fd = Unix.openfile name [ Unix.O_WRONLY ] 0o600 in
    let c = C.create name C.FileChannel C.OutChannel true (Some fd) in
    C.set_io_functions c (fun _ _ _ -> 0) (fun _ _ _ -> raise exn);
    C.output_string c "abc";
    if gone then Unix.close fd;
    let r = guard (fun () -> C.close c; "()") in
    let closed = match Unix.fstat fd with _ -> Unix.close fd; false | exception Unix.Unix_error _ -> true in
    line ("close, the writer raises " ^ what) "" (Printf.sprintf "%s; the descriptor is closed: %b" r closed);
    Sys.remove name)
    [ "a Unix_error", refused, false; "Failure", Failure "no room", false;
      "Failure and the descriptor is closed already", Failure "no room", true ]
