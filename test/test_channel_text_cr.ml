(* Lm_channel in text mode (create with binary = false; Windows only), when
   what the reader gives ends in "\r" (2026-12-22). What follows decides: "\n"
   makes it a line ending, anything else leaves it as it is. It has to wait for
   the next read, and that read can refuse (EAGAIN), give one more "\r", or
   find the end of the file. The input functions must give the text, with each
   "\r\n" read as "\n" in text mode and untouched elsewhere, and what comes
   before the "\r" must not wait for a second read. The answers are compared
   with the text, so they are the same on every platform. *)
open Pin
module C = Lm_channel

let text_mode = Sys.os_type = "Win32"

let state = ref 879
let next () = state := (!state * 1103515245 + 12345) land 0x7fffffff; !state lsr 8
let pick n = next () mod n

(* Every "\r\n" as "\n". *)
let translated s =
  if not text_mode then s
  else begin
    let b = Buffer.create 100 in
    String.iteri (fun i c -> if not (c = '\r' && i + 1 < String.length s && s.[i + 1] = '\n') then Buffer.add_char b c) s;
    Buffer.contents b
  end

(* The parts one by one, each as far as there is room; "!" is a refusal. *)
let reads = ref 0
let parts l =
  let l = ref l in
  fun b o len -> incr reads; match !l with
    | [] -> 0
    | "!" :: t -> l := t; raise (Unix.Unix_error (Unix.EAGAIN, "read", ""))
    | s :: t ->
      let n = min len (String.length s) in
      l := if n = String.length s then t else String.sub s n (String.length s - n) :: t;
      Bytes.blit_string s 0 b o n; n

let channel l =
  let c = C.create "c" C.FileChannel C.InChannel false None in
  C.set_io_functions c (parts l) (fun _ _ l -> l); c

let rec again f = try f () with Unix.Unix_error (Unix.EAGAIN, _, _) -> again f

module Action = struct
  type action = string
  let pp_print_action out s = Lm_printf.pp_print_string out s
  let hash = Hashtbl.hash
  let compare = compare
  let choose = min
end
module L = Lm_lexer.MakeLexer (C.LexerInput) (Action)
let lexer = snd (L.add_clause (snd (L.add_clause L.empty "any" "[a-z\r\n]")) "end" "\\'")

let by_char c = String.make 1 (C.input_char c)
let by_line c = C.input_entire_line c
let by_lexer c = match L.lex lexer c with "any", _, s, _ -> s | _ -> raise End_of_file
let mixed c = match pick 3 with 0 -> by_char c | 1 -> by_line c | _ -> by_lexer c

let all f c =
  let b = Buffer.create 100 in
  (try while true do Buffer.add_string b (again (fun () -> f c)) done with End_of_file -> ());
  Buffer.contents b

let ways = [ "by character", by_char; "by line", by_line; "by a lexer", by_lexer ]
let whole l = String.concat "" (List.filter (fun s -> s <> "!") l)

let () =
  List.iter (fun l ->
    List.iter (fun (name, f) ->
      let got = guard (fun () -> all f (channel l)) in
      line (list str l) name (if got = translated (whole l) then "the text" else "NOT THE TEXT: " ^ str got)) ways)
    [ [ "ab\r\nc\r"; "\nd\r\n" ]; [ "ab\r\nc\r"; "!"; "\nd\r\n" ]; [ "\r"; "!"; "!"; "\n" ]; [ "a\r"; "\r"; "!"; "\n" ];
      [ "a\r"; "b" ]; [ "a\r"; "!"; "b" ]; [ "a\r" ]; [ "\r" ]; [ "a\r"; "!" ] ]

let () =
  let ok = ref 0 in
  for _ = 1 to 300 do
    let l = List.init (1 + pick 30) (fun _ -> match pick 4 with
      | 0 -> "!"
      | _ -> String.init (1 + pick (if pick 20 = 0 then 3000 else 6)) (fun _ -> match pick 4 with 0 -> '\r' | 1 -> '\n' | _ -> Char.chr (97 + pick 26))) in
    if guard (fun () -> all mixed (channel l)) = translated (whole l) then incr ok
  done;
  line "300 random texts, three ways mixed" "" (Printf.sprintf "%d are the text" !ok)

let () =
  let c = channel [ "50%\r"; "!"; "60%\r" ] in
  reads := 0;
  let three () = let a = by_char c in let b = by_char c in let d = by_char c in str (a ^ b ^ d) in
  let r = guard three in
  line "\"50%\\r\", three characters" r (Printf.sprintf "%d read" !reads);
  let c = channel [ "a\r"; "\nb" ] in
  let a = by_char c in
  let read () = let b = Bytes.create 10 in let n = C.read c b 0 10 in Bytes.sub_string b 0 n in
  let b = read () in let d = read () in
  line "\"a\\r\", \"\\nb\": input_char, read, read" "" (String.concat " " (List.map str [ a; b; d ]))

(* A "\r" that comes alone, then a refusal (elsewhere than in text mode the
   refusal comes first, since "\r" waits for nothing there): a lexer still
   knows whether it stands at the beginning of a line. *)
let () =
  let lexer = snd (L.add_clause (snd (L.add_clause L.empty "at the beginning" "^[a-z\r\n]")) "in the line" "[a-z\r\n]") in
  List.iter (fun first ->
    let c = channel (if text_mode then [ first; "\r"; "!"; "a" ] else [ first; "!"; "\r"; "a" ]) in
    for _ = 1 to String.length first do ignore (C.input_char c) done;
    let r = match C.input_char c with _ -> "no refusal" | exception Unix.Unix_error _ -> "refused" in
    line ("after " ^ str first ^ ", a refusal at a lone \"\\r\"") r
      (guard (fun () -> let name, _, s, _ = L.lex lexer c in name ^ " " ^ str s)))
    [ "\n"; "x"; "x\n"; "\nx" ]

(* The buffer of a string channel is the string. It can have no room for what
   a reader, set later, gives. *)
let () =
  List.iter (fun n ->
    List.iter (fun (name, f) ->
      let c = C.of_string (String.make n 's') in
      C.set_io_functions c (parts [ "ab"; "!"; "c\n" ]) (fun _ _ l -> l);
      line (Printf.sprintf "a string of %d and then \"abc\\n\" from a reader" n) name (guard (fun () -> str (all f c)))) ways)
    [ 0; 1; 2 ]

(* On a file: tell counts the "\r" that waits, and output discards it. *)
let () =
  let name = Filename.temp_file "cr" ".txt" in
  let file s =
    Out_channel.with_open_bin name (fun oc -> output_string oc s);
    C.create name C.FileChannel C.InOutChannel false (Some (Unix.openfile name [ Unix.O_RDWR ] 0)) in
  let c = file "ab\r" in
  let a = by_char c in let p = C.tell c in let b = by_char c in let q = C.tell c in
  line "a file \"ab\\r\": tell after each character" (str (a ^ b)) (Printf.sprintf "%d %d" p q);
  C.output_string c "X"; C.flush c;
  line "then output, then the rest" "" (guard (fun () -> str (by_char c)));
  C.close c;
  let c = file "" in
  C.set_io_functions c (parts (if text_mode then [ "\r"; "!"; "b" ] else [ "!"; "b" ])) (fun _ _ l -> l);
  let r = match C.input_char c with _ -> "no refusal" | exception Unix.Unix_error _ -> "refused" in
  C.output_string c "X";
  line "a \"\\r\" alone that waits, then output, then a character" r (guard (fun () -> str (by_char c)));
  C.close c;
  let c = file "" in
  let read = parts [ "xyz\r"; "bc" ] in
  C.set_io_functions c (fun b o l -> C.output_string c "?"; read b o l) (fun _ _ l -> l);
  line "a file whose reader outputs while a \"\\r\" waits" "" (guard (fun () ->
    let s = String.init 5 (fun _ -> C.input_char c) in
    let _, l, ch, _, _ = Lm_location.dest_loc (C.loc c) in Printf.sprintf "%s at %d:%d" (str s) l ch));
  C.close c;
  Sys.remove name
