(* Lm_channel.set_binary_mode on output channels (2026-12-22), for channels
   that are created binary and created text. Fixed cases: a switch in each
   direction, a switch and back, and 3000 letters and 3000 newlines after a
   switch; then a switch while a write is pending, because the writer
   refused all of it or took two bytes first. Then 400 random sequences of
   output, flush and set_binary_mode, with at most a buffer of output
   waiting, through a writer that takes everything, takes a part or refuses.
   Every request that the writer gets is compared with a model: a flush
   takes what is buffered, with "\r\n" for "\n" if the channel is in text
   mode at that time, and until all of that is written each request is the
   rest of it, whatever the mode is by then. Text mode exists only on
   Windows; elsewhere the mode does nothing and the model never translates,
   so all platforms share one expected file. *)
open Pin
module C = Lm_channel

let windows = Sys.os_type = "Win32"
let on_wire binary s =
  if binary || not windows then s else String.concat "\r\n" (String.split_on_char '\n' s)

let channel binary =
  let wire = Buffer.create 100 in
  let c = C.create "c" C.FileChannel C.OutChannel binary None in
  C.set_io_functions c (fun _ _ _ -> 0) (fun buf off len -> Buffer.add_subbytes wire buf off len; len);
  c, wire

let mode b = if b then "binary" else "text"

(* Create in the first mode, set the others, output s, flush. *)
let case what modes s =
  let first = List.hd modes and last = List.nth modes (List.length modes - 1) in
  let c, wire = channel first in
  List.iter (C.set_binary_mode c) (List.tl modes);
  line (String.concat ", then " (List.map mode modes) ^ ", " ^ what) "" (guard (fun () ->
    C.output_string c s; C.flush c;
    "as the model: " ^ string_of_bool (Buffer.contents wire = on_wire last s)))

let () =
  List.iter (fun modes ->
      case "\"a\\nbcd\\ne\"" modes "a\nbcd\ne";
      case "3000 letters" modes (String.init 3000 (fun i -> Char.chr (97 + i mod 26)));
      case "3000 newlines" modes (String.make 3000 '\n'))
    [ [ true ]; [ false ]; [ true; false ]; [ false; true ]; [ true; false; true ]; [ false; true; false ] ]

(* Output first in one mode, a flush that is refused after [taken] bytes,
   the other mode, output second, flush. *)
let pending binary taken =
  let c, wire = channel binary in
  let room = ref taken in
  C.set_io_functions c (fun _ _ _ -> 0) (fun buf off len ->
    if !room = 0 then raise (Unix.Unix_error (Unix.EAGAIN, "write", ""));
    let n = min len !room in
    Buffer.add_subbytes wire buf off n;
    room := !room - n;
    n);
  let first = "a\nb\nc\n" and second = "d\ne" in
  line (Printf.sprintf "%s, refused after %d bytes, then %s" (mode binary) taken (mode (not binary))) "" (guard (fun () ->
    C.output_string c first;
    let refused = match C.flush c with () -> false | exception Unix.Unix_error _ -> true in
    C.set_binary_mode c (not binary);
    C.output_string c second;
    room := 100;
    C.flush c;
    Printf.sprintf "refused: %b, the first in the old mode, the second in the new: %b" refused
      (Buffer.contents wire = on_wire binary first ^ on_wire (not binary) second)))

let () = List.iter (fun binary -> pending binary 0; pending binary 2) [ true; false ]

(* The same when a select has written the first two bytes: select writes to a
   socket that is ready, once each time. The writer here keeps what it gets,
   so the socket itself carries nothing. *)
let selected binary =
  let a, b = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let c = C.create "c" C.SocketChannel C.OutChannel binary (Some a) in
  let wire = Buffer.create 100 in
  C.set_io_functions c (fun _ _ _ -> 0) (fun buf off len ->
    let n = min 2 len in Buffer.add_subbytes wire buf off n; n);
  let first = "a\nb\nc\n" and second = "d\ne" in
  let select () = ignore (C.select [] [ c ] [] 5.0) in
  C.output_string c first;
  select ();
  let taken = Buffer.length wire in
  C.set_binary_mode c (not binary);
  C.output_string c second;
  for _ = 1 to 20 do select () done;
  line (Printf.sprintf "%s, a select, then %s, then more of them" (mode binary) (mode (not binary))) ""
    (Printf.sprintf "%d bytes at first, the first in the old mode, the second in the new: %b" taken
      (Buffer.contents wire = on_wire binary first ^ on_wire (not binary) second));
  Unix.close a; Unix.close b

let () = selected true; selected false

let state = ref 86421
let next () = state := (!state * 1103515245 + 12345) land 0x7fffffff; !state lsr 8
let pick n = next () mod n
let text n = String.init n (fun _ -> match pick 6 with 0 -> '\n' | 1 -> '\r' | _ -> Char.chr (97 + pick 26))

(* How many switches found a write pending, over all runs. *)
let late = ref 0

let run () =
  let binary = ref (pick 2 = 0) in
  let c, _ = channel !binary in
  let ok = ref true in
  let check b = if not b then ok := false in
  (* The model: [pending] is what a flush has taken and not written, as it
     goes on the wire; [held] is its size in the channel's buffer. *)
  let pending = ref "" and held = ref 0 and waits = Buffer.create 100 in
  C.set_io_functions c (fun _ _ _ -> 0) (fun buf off len ->
    if !pending = "" then begin
      pending := on_wire !binary (Buffer.contents waits);
      held := Buffer.length waits;
      Buffer.clear waits
    end;
    check (Bytes.sub_string buf off len = !pending);
    let n = match pick 3 with
      | 0 -> raise (Unix.Unix_error (Unix.EAGAIN, "write", ""))
      | 1 -> 1 + pick len
      | _ -> len in
    pending := String.sub !pending n (String.length !pending - n);
    if !pending = "" then held := 0;
    n);
  let flush () =
    match C.flush c with
    | () -> check (!pending = "" && Buffer.length waits = 0); true
    | exception Unix.Unix_error _ -> check (!pending <> ""); false in
  let rec settle n = if not (flush ()) then if n = 0 then check false else settle (n - 1) in
  for _ = 1 to 30 do
    match pick 5 with
    | 0 | 1 ->
      binary := pick 2 = 0;
      if !pending <> "" then incr late;
      C.set_binary_mode c !binary
    | 2 -> ignore (flush ())
    | _ ->
      let s = text (pick 900) in
      if !held + Buffer.length waits + String.length s > 4096 then settle 100;
      Buffer.add_string waits s;
      C.output_string c s
  done;
  settle 100;
  !ok

let () =
  let ok = ref 0 in
  for _ = 1 to 400 do if (try run () with _ -> false) then incr ok done;
  line "400 random sequences, every request as the model has it" "" (string_of_bool (!ok = 400));
  line "a write was pending at 400 switches or more" "" (string_of_bool (!late >= 400))
