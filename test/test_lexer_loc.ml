(* Lm_lexer over Lm_channel: the location of a lexeme, and what stands before
   it (2026-12-22). First one line, lexeme by lexeme. Then random texts of
   9000 characters, longer than a channel's buffer (4096), against a cursor
   on the text: each step tries a lexer that looks far ahead for a closing
   quote and often fails, which must take nothing, or reads one character
   with a lexer that says whether it stands at the beginning of a line (^).
   The location must be where the lexeme stands. The reader of of_fun gives
   random parts and refuses now and then (EAGAIN); the step is tried again. *)
open Pin
module C = Lm_channel

let state = ref 877
let next () = state := (!state * 1103515245 + 12345) land 0x7fffffff; !state lsr 8
let pick n = next () mod n

module Action = struct
  type action = string
  let pp_print_action out s = Lm_printf.pp_print_string out s
  let hash = Hashtbl.hash
  let compare = compare
  let choose = min
end
module L = Lm_lexer.MakeLexer (C.LexerInput) (Action)
let lexer l = List.fold_left (fun l (name, r) -> snd (L.add_clause l name r)) L.empty l

let ends loc = let _, a, b, c, d = Lm_location.dest_loc loc in (a, b), (c, d)
let show_ends loc = let (a, b), (c, d) = ends loc in Printf.sprintf "%d:%d-%d:%d" a b c d

let () =
  let l = lexer [ "word", "[a-z]+"; "number", "[0-9]+"; "op", "[=+]"; "newline", "\\n"; "space", " +" ] in
  let c = C.of_loc_string "f" 7 4 "let x = 10\ny = x+1" in
  let rec go () = match L.lex l c with
    | name, loc, s, _ -> line name (str s) (show_ends loc); go ()
    | exception Failure e -> line "then" "" e in
  go ();
  let c = C.of_string "abc def" in
  ignore (C.input_char c);
  C.set_line c "g" 20;
  ignore (C.input_char c);
  line "one character, set_line 20, one character" "" (show_ends (C.loc c));
  (match L.lex l c with _, loc, s, _ -> line "then the word" (str s) (show_ends loc));
  let c = C.of_string "ab last" in
  for _ = 1 to 3 do ignore (C.input_char c) done;
  line "a word at the end, after three characters" "" (guard (fun () ->
    let _, loc, s, _ = L.lex (lexer [ "last", "[a-z]+$" ]) c in str s ^ " " ^ show_ends loc));
  let l = lexer [ "number", "[0-9]+" ] in
  let c = C.of_string "ab\n12 cd" in
  (match L.search l c with
   | Some (_, loc, skipped, s, _) -> line "search, the skipped text counts" (str (skipped ^ s)) (show_ends loc)
   | None -> line "search" "" "None");
  match L.searchto l c with
  | L.LexSkipped (loc, s) -> line "searchto, no match" (str s) (show_ends loc)
  | _ -> line "searchto" "" "?"

let far = lexer [ "quoted", "\"[^\"]*\"" ]
let one = lexer [ "at the beginning", "^[a-z\"\\n]"; "in the line", "[a-z\"\\n]" ]

(* The place after s, from the place before it. *)
let past s place = String.fold_left (fun (l, c) ch -> if ch = '\n' then l + 1, 0 else l, c + 1) place s

exception Differs of string
let run make =
  let t = String.init 9000 (fun _ -> match pick 3000 with 0 | 1 -> '"' | n when n < 60 -> '\n' | _ -> Char.chr (97 + pick 26)) in
  let c = make t in
  let p = ref 0 and at = ref (1, 0) in
  let rec again f = try f () with Unix.Unix_error (Unix.EAGAIN, _, _) -> again f in
  let step what name loc s want_name want =
    if name <> want_name || s <> want then raise (Differs what);
    let after = past want !at in
    if ends loc <> (!at, after) then raise (Differs "location");
    p := !p + String.length want; at := after in
  try
    while !p < String.length t do
      if pick 200 = 0 then begin
        let n = min (1 + pick 700) (String.length t - !p) in
        let b = Bytes.create n in
        (* input_buffer takes a part before a refusal, so ask char by char *)
        for i = 0 to n - 1 do Bytes.set b i (again (fun () -> C.input_char c)) done;
        if Bytes.to_string b <> String.sub t !p n then raise (Differs "input");
        p := !p + n; at := past (Bytes.to_string b) !at
      end;
      if !p < String.length t then begin
        let close = if t.[!p] = '"' then String.index_from_opt t (!p + 1) '"' else None in
        (match again (fun () -> L.lex far c), close with
         | (name, loc, s, _), Some e -> step "quoted" name loc s "quoted" (String.sub t !p (e + 1 - !p))
         | _, None -> raise (Differs "a match")
         | exception Failure _ -> if close <> None then raise (Differs "no match"));
        if !p < String.length t then begin
          let name, loc, s, _ = again (fun () -> L.lex one c) in
          let first = !p = 0 || t.[!p - 1] = '\n' in
          step "the beginning of a line" name loc s (if first then "at the beginning" else "in the line") (String.make 1 t.[!p])
        end
      end
    done;
    "as the model"
  with Differs s -> s ^ " differs"

let source s =
  let off = ref 0 in
  fun b o l ->
    if pick 6 = 0 then raise (Unix.Unix_error (Unix.EAGAIN, "read", ""));
    let n = min l (String.length s - !off) in
    let n = if n > 1 then 1 + pick n else n in
    Bytes.blit_string s !off b o n; off := !off + n; n

let () =
  List.iter (fun (name, make) ->
    let h = Hashtbl.create 5 in
    for _ = 1 to 40 do
      let r = guard (fun () -> run make) in
      Hashtbl.replace h r (1 + try Hashtbl.find h r with Not_found -> 0)
    done;
    line (name ^ ": 40 random texts") ""
      (String.concat ", " (List.sort compare (Hashtbl.fold (fun r n l -> Printf.sprintf "%d %s" n r :: l) h []))))
    [ "of_string", C.of_string; "of_fun", (fun s -> C.of_fun (source s) (fun _ _ l -> l)) ]
