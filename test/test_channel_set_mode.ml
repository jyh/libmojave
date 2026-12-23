(* Lm_channel.set_binary_mode on output channels (2026-12-22), for channels
   that are created binary and created text. Fixed cases: a switch in each
   direction, a switch and back, and 3000 letters and 3000 newlines after a
   switch. Then 200 random sequences of output, flush and set_binary_mode,
   with less than a buffer between two flushes, against a model: a flush
   writes what is buffered, with "\r\n" for "\n" if the channel is in text
   mode at that time. Text mode exists only on Windows; elsewhere the mode
   does nothing and the model never translates, so all platforms share one
   expected file. *)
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

let state = ref 86421
let next () = state := (!state * 1103515245 + 12345) land 0x7fffffff; !state lsr 8
let pick n = next () mod n
let text n = String.init n (fun _ -> match pick 6 with 0 -> '\n' | 1 -> '\r' | _ -> Char.chr (97 + pick 26))

let run () =
  let binary = ref (pick 2 = 0) in
  let c, wire = channel !binary in
  let want = Buffer.create 100 and waits = Buffer.create 100 in
  let flush () =
    C.flush c;
    Buffer.add_string want (on_wire !binary (Buffer.contents waits));
    Buffer.clear waits in
  for _ = 1 to 20 do
    match pick 4 with
    | 0 -> binary := pick 2 = 0; C.set_binary_mode c !binary
    | 1 -> flush ()
    | _ ->
      let s = text (pick 900) in
      if Buffer.length waits + String.length s >= 4000 then flush ();
      Buffer.add_string waits s; C.output_string c s
  done;
  flush ();
  Buffer.contents wire = Buffer.contents want

let () =
  let ok = ref 0 in
  for _ = 1 to 200 do if (try run () with _ -> false) then incr ok done;
  line "200 random sequences, each equal to the model" "" (string_of_bool (!ok = 200))
