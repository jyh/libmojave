(* Lm_channel, a channel for both directions whose input and output have
   nothing to do with each other (2026-12-22): of_fun, and a pipe and a
   socket channel with functions of their own. Output must not take away
   input that is buffered and not read, and the location is where reading
   has reached. First a program that answers each line it reads. Then 200
   random sequences for each kind, against a model: the input is a cursor on
   a text, the output a Buffer; loc is checked after each step, also while
   output waits in the buffer. The reader gives a random part of what is
   asked. Then input alone: the location in a text longer than the buffer
   (4096 bytes), line by line. Then a reader that has nothing for now (an end
   of file, or EAGAIN) and data after it: a lexer must still know what stood
   before, for its ^. Last, output alone: 200 random sequences for each kind,
   location as the model; and output on a channel that is not for output
   only, whose location is its input's. *)
open Pin
module C = Lm_channel

let state = ref 1222
let next () = state := (!state * 1103515245 + 12345) land 0x7fffffff; !state lsr 8
let pick n = next () mod n
let text n = String.init n (fun _ -> match pick 9 with 0 -> '\n' | _ -> Char.chr (97 + pick 26))

let source s part =
  let off = ref 0 in
  fun b o l ->
    let n = min l (String.length s - !off) in
    let n = if part && n > 1 then 1 + pick n else n in
    Bytes.blit_string s !off b o n; off := !off + n; n

let sink () =
  let wire = Buffer.create 100 in
  wire, fun b o l -> Buffer.add_subbytes wire b o l; l

let made ?(mode = C.InOutChannel) kind read write =
  let c = C.create "c" kind mode true None in
  C.set_io_functions c read write; c

let kinds = [ "of_fun", C.of_fun; "a pipe channel", made C.PipeChannel; "a socket channel", made C.SocketChannel;
              "a file channel with no descriptor", made C.FileChannel ]

let where c = let _, l, ch, _, _ = Lm_location.dest_loc (C.loc c) in l, ch

let echo make =
  let wire, write = sink () in
  let c = make (source "one\ntwo\nthree\n" false) write in
  let rec go n = if n = 0 then "no end" else match C.input_line c with
    | l -> C.output_string c ("<" ^ l ^ ">"); C.flush c; go (n - 1)
    | exception End_of_file -> str (Buffer.contents wire) in
  go 10

let run make =
  let t = text 9000 and good = ref true and p = ref 0 in
  let wire, write = sink () in
  let c = make (source t true) write in
  let sent = Buffer.create 100 in
  let check b = if not b then good := false in
  for _ = 1 to 30 do
    (match pick 6 with
     | 0 -> check (C.input_char c = t.[!p]); incr p
     | 1 -> let n = 1 + pick 200 in
       let b = Bytes.create n in C.input_buffer c b 0 n; check (Bytes.to_string b = String.sub t !p n); p := !p + n
     | 2 -> let e = String.index_from t !p '\n' in
       check (C.input_line c = String.sub t !p (e - !p)); p := e + 1
     | 3 -> let s = text (pick 30) in C.output_string c s; Buffer.add_string sent s
     | 4 -> C.output_char c 'X'; Buffer.add_char sent 'X'
     | _ -> C.flush c; check (Buffer.contents wire = Buffer.contents sent));
    let before = String.sub t 0 !p in
    let line = List.length (String.split_on_char '\n' before) in
    let start = match String.rindex_opt before '\n' with Some i -> i + 1 | None -> 0 in
    check (where c = (line, !p - start))
  done;
  C.flush c;
  !good && Buffer.contents wire = Buffer.contents sent

let () =
  List.iter (fun (name, make) ->
    line (name ^ ": answer each line that is read") "" (guard (fun () -> echo make));
    let ok = ref 0 in
    for _ = 1 to 200 do if (try run make with End_of_file | Not_found | Invalid_argument _ -> false) then incr ok done;
    line (name ^ ": 200 random sequences, data and location as the model") "" (string_of_bool (!ok = 200)))
    kinds

let () =
  let t = String.concat "" (List.init 2000 (fun i -> Printf.sprintf "line %d\n" (i + 1))) in
  let wrong c =
    let bad = ref [] in
    for i = 1 to 2000 do
      ignore (C.input_line c);
      if where c <> (i + 1, 0) then bad := i :: !bad
    done;
    match List.rev !bad with
    | [] -> "right after each"
    | i :: _ as l -> Printf.sprintf "wrong after %d of them, first after line %d" (List.length l) i in
  line "of_fun: the location after each of 2000 lines" "" (wrong (C.of_fun (source t false) (fun _ _ l -> l)));
  line "of_string: the same" "" (wrong (C.of_string t));
  let name = Filename.temp_file "two" ".txt" in
  Out_channel.with_open_bin name (fun oc -> output_string oc t);
  let c = C.create name C.FileChannel C.InChannel true (Some (Unix.openfile name [ Unix.O_RDONLY ] 0)) in
  line "a file: the same" "" (wrong c);
  C.close c;
  Sys.remove name

(* The parts one by one; "" is an end of file, "!" a refusal. *)
let parts l =
  let l = ref l in
  fun b o _ -> match !l with
    | [] -> 0
    | "!" :: t -> l := t; raise (Unix.Unix_error (Unix.EAGAIN, "read", ""))
    | s :: t -> l := t; Bytes.blit_string s 0 b o (String.length s); String.length s

module Action = struct
  type action = string
  let pp_print_action out s = Lm_printf.pp_print_string out s
  let hash = Hashtbl.hash
  let compare = compare
  let choose = min
end
module L = Lm_lexer.MakeLexer (C.LexerInput) (Action)

let lexer =
  List.fold_left (fun l (name, r) -> snd (L.add_clause l name r)) L.empty
    [ "comment", "^#.*"; "hash", "#"; "word", "[a-z]+" ]

let () =
  List.iter (fun (name, l) ->
    let c = C.of_fun (parts l) (fun _ _ l -> l) in
    let rec eat () = match C.input_char c with
      | _ -> eat ()
      | exception End_of_file -> "end"
      | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> "EAGAIN" in
    let stop = eat () in
    let l, ch = where c in
    let token = guard (fun () -> let name, _, s, _ = L.lex lexer c in name ^ " " ^ str s) in
    line name "" (Printf.sprintf "%s at %d:%d, then %s" stop l ch token))
    [ "a line, an end, #two", [ "x = 1 "; ""; "#two\n" ];
      "a line, EAGAIN, #two", [ "x = 1 "; "!"; "#two\n" ];
      "a line and its newline, EAGAIN, #two", [ "x = 1\n"; "!"; "#two\n" ];
      "nothing, EAGAIN, #two", [ "!"; "#two\n" ] ]

let run_out make =
  let good = ref true and sent = Buffer.create 100 in
  let wire = Buffer.create 100 in
  let write b o l = let n = if l > 1 then 1 + pick l else l in Buffer.add_subbytes wire b o n; n in
  let c = make (fun _ _ _ -> 0) write in
  for _ = 1 to 30 do
    (match pick 4 with
     | 0 -> C.output_char c '\n'; Buffer.add_char sent '\n'
     | 1 -> C.flush c; if Buffer.contents wire <> Buffer.contents sent then good := false
     | _ -> let s = text (pick 900) in C.output_string c s; Buffer.add_string sent s);
    let s = Buffer.contents sent in
    let start = match String.rindex_opt s '\n' with Some i -> i + 1 | None -> 0 in
    if where c <> (List.length (String.split_on_char '\n' s), String.length s - start) then good := false
  done;
  !good

let () =
  List.iter (fun (name, kind) ->
    let ok = ref 0 in
    for _ = 1 to 200 do if run_out (made ~mode:C.OutChannel kind) then incr ok done;
    line (name ^ " for output only: 200 random sequences, location as the model") "" (string_of_bool (!ok = 200)))
    [ "a file channel", C.FileChannel; "a pipe channel", C.PipeChannel; "a socket channel", C.SocketChannel ];
  List.iter (fun (name, make) ->
    let c = make (source "one\ntwo\n" false) (fun _ _ l -> l) in
    let at what = let l, ch = where c in Printf.sprintf "%s %d:%d" what l ch in
    let a = C.output_string c "a\nb\nxy"; at "buffered" in
    let b = C.flush c; at "flushed" in
    let d = ignore (C.input_line c); C.output_string c "\n\n\n"; at "a line read, more buffered" in
    let e = C.flush c; at "flushed" in
    line (name ^ ": output does not move the location") "" (String.concat ", " [ a; b; d; e ]))
    (kinds @ [ "a socket channel for input", made ~mode:C.InChannel C.SocketChannel ])
