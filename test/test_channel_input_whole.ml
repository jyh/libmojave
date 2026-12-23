(* Lm_channel: what an input function has taken when the reader refuses more
   (EAGAIN) stays in the channel, and the next call finds it (2026-12-22).
   First one text in parts, with a refusal in the middle of a line. Then
   random texts of 9000 characters, longer than the buffer (4096), through
   of_fun, against a cursor on the text: input_char, input_line,
   input_entire_line, input_buffer, read and a lexer with ^, each tried again
   after a refusal, by the same function or by another one. The data, the
   location and what the lexer takes for the beginning of a line must be the
   text's. At the end of the text input_line gives the part of a line that is
   there, and input_buffer raises End_of_file. *)
open Pin
module C = Lm_channel

let state = ref 878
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
let lexer =
  List.fold_left (fun l (name, r) -> snd (L.add_clause l name r)) L.empty
    [ "at the beginning", "^[a-z\\n]"; "in the line", "[a-z\\n]" ]

let refuse () = raise (Unix.Unix_error (Unix.EAGAIN, "read", ""))

(* The parts one by one; "!" is a refusal. *)
let parts l =
  let l = ref l in
  fun b o _ -> match !l with
    | [] -> 0
    | "!" :: t -> l := t; refuse ()
    | s :: t -> l := t; Bytes.blit_string s 0 b o (String.length s); String.length s

let block n c =
  let b = Bytes.make n '.' in
  C.input_buffer c b 0 n; Bytes.to_string b

let () =
  List.iter (fun (name, f) ->
    let c = C.of_fun (parts [ "one\ntw"; "!"; "o\n"; "!"; "three\nfour" ]) (fun _ _ l -> l) in
    let try_ () = match f c with
      | s -> str s
      | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> "EAGAIN"
      | exception End_of_file -> "end" in
    line name "" (String.concat ", " (List.init 9 (fun _ -> try_ ()))))
    [ "input_line", C.input_line; "input_entire_line", C.input_entire_line; "input_buffer of 5", block 5 ]

let () =
  let c = C.of_fun (parts [ "one"; "two" ]) (fun _ _ l -> l) in
  let b = Bytes.make 5 '.' in
  line "input_buffer of 5 at 1 in 5" "" (guard (fun () -> C.input_buffer c b 1 5; "()"));
  line "then" (str (Bytes.to_string b)) (guard (fun () -> str (block 6 c)))

(* A reader that outputs to its own channel, whose writer refuses once: the
   refusal comes when there is input in the buffer, in the middle of a line. *)
let () =
  List.iter (fun (name, f) ->
    let said = Buffer.create 10 and refusing = ref true in
    let c = ref (C.of_string "") in
    let read = parts [ "on"; "e\ntwo\n" ] in
    let first = ref true in
    c := C.of_fun
      (fun b o l -> if !first then first := false else C.output_string !c "?"; read b o l)
      (fun b o l -> if !refusing then (refusing := false; refuse ()) else (Buffer.add_subbytes said b o l; l));
    let try_ () = match f !c with s -> str s | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> "EAGAIN" in
    let a = try_ () in let b = try_ () in let d = try_ () in
    line ("a reader that outputs, " ^ name) "" (String.concat ", " [ a; b; d; "said " ^ str (Buffer.contents said) ]))
    [ "input_line", C.input_line; "input_buffer of 4", block 4 ]

(* The same on a file with a descriptor, where output discards the input: the
   reader does it when all of the input has been read. *)
let () =
  let name = Filename.temp_file "whole" ".txt" in
  let c = C.create name C.FileChannel C.InOutChannel true (Some (Unix.openfile name [ Unix.O_RDWR ] 0)) in
  let read = parts [ "one\n"; "two\n"; "three\n" ] in
  C.set_io_functions c (fun b o l -> C.output_string c "?"; read b o l) (fun _ _ l -> l);
  let at () = let _, l, ch, _, _ = Lm_location.dest_loc (C.loc c) in Printf.sprintf " at %d:%d" l ch in
  let next () = let s = str (C.input_line c) in s ^ at () in
  let l1 = next () in let l2 = next () in let l3 = next () in
  line "a file whose reader outputs, input_line" "" (String.concat ", " [ l1; l2; l3 ]);
  let read = parts [ "ab"; "cd" ] in
  C.set_io_functions c (fun b o l -> C.output_string c "x\ny"; read b o l) (fun _ _ l -> l);
  let next () = let s = str (String.make 1 (C.input_char c)) in s ^ at () in
  let l1 = next () in let l2 = next () in let l3 = next () in let l4 = next () in
  line "two lines each time, input_char" "" (String.concat ", " [ l1; l2; l3; l4 ]);
  C.close c; Sys.remove name

(* The refusal comes when nothing has been taken yet: the next lexeme is still
   in the middle of a line. *)
let () =
  List.iter (fun (name, f) ->
    let refusing = ref true in
    let c = ref (C.of_string "") in
    let read = parts [ "a"; "bc\n" ] in
    let first = ref true in
    c := C.of_fun
      (fun b o l -> if !first then first := false else C.output_string !c "?"; read b o l)
      (fun _ _ l -> if !refusing then (refusing := false; refuse ()) else l);
    let a = String.make 1 (C.input_char !c) in
    let b = match f !c with s -> str s | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> "EAGAIN" in
    line ("a reader that outputs after \"" ^ a ^ "\", " ^ name ^ ", then a lexer") b
      (guard (fun () -> let name, _, s, _ = L.lex lexer !c in name ^ " " ^ str s)))
    [ "input_char", (fun c -> String.make 1 (C.input_char c)); "input_line", C.input_line; "input_buffer of 2", block 2 ]

(* A file has one position: input after output starts where the output ended. *)
let () =
  let name = Filename.temp_file "whole" ".txt" in
  let c = C.create name C.FileChannel C.InOutChannel true (Some (Unix.openfile name [ Unix.O_RDWR ] 0)) in
  C.set_io_functions c (parts [ "on"; "!"; "e\n" ]) (fun _ _ l -> l);
  let at () = let _, l, ch, _, _ = Lm_location.dest_loc (C.loc c) in Printf.sprintf " at %d:%d" l ch in
  C.output_string c "a\nbcd";
  let try_ () = match C.input_line c with s -> str s | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> "EAGAIN" in
  let a = at () in let b = try_ () in let b = b ^ at () in let d = try_ () in
  line "a file, two lines written, input_line" "" (String.concat ", " [ a; b; d ^ at () ]);
  C.close c; Sys.remove name

let source s =
  let off = ref 0 in
  fun b o l ->
    if pick 3 = 0 then refuse ();
    let n = min l (String.length s - !off) in
    let n = if n > 1 then 1 + pick (min n 400) else n in
    Bytes.blit_string s !off b o n; off := !off + n; n

let past s place = String.fold_left (fun (l, c) ch -> if ch = '\n' then l + 1, 0 else l, c + 1) place s

exception Differs of string
let refusals = ref 0
let run () =
  let n = 9000 in
  let t = String.init n (fun _ -> match pick 150 with 0 -> '\n' | _ -> Char.chr (97 + pick 26)) in
  let c = C.of_fun (source t) (fun _ _ l -> l) in
  let p = ref 0 and at = ref (1, 0) in
  let where () = let _, l, ch, _, _ = Lm_location.dest_loc (C.loc c) in l, ch in
  let to_newline incl =
    match String.index_from_opt t !p '\n' with
    | Some i -> String.sub t !p (i - !p), i + (if incl then 1 else 0) - !p, i + 1
    | None -> String.sub t !p (n - !p), n - !p, n in
  let took what got want upto =
    if got <> want then raise (Differs what);
    at := past (String.sub t !p (upto - !p)) !at; p := upto in
  try
    while !p < n do
      (try match pick 6 with
         | 0 -> took "input_char" (String.make 1 (C.input_char c)) (String.make 1 t.[!p]) (!p + 1)
         | 1 -> let want, _, e = to_newline false in took "input_line" (C.input_line c) want e
         | 2 -> let _, len, e = to_newline true in took "input_entire_line" (C.input_entire_line c) (String.sub t !p len) e
         | 3 -> let k = min (1 + pick 900) (n - !p) in took "input_buffer" (block k c) (String.sub t !p k) (!p + k)
         | 4 when C.poll c -> (* loc does not count what read takes past the buffer *)
           let b = Bytes.create 50 in
           let k = C.read c b 0 50 in took "read" (Bytes.sub_string b 0 k) (String.sub t !p k) (!p + k)
         | _ -> let name, _, s, _ = L.lex lexer c in
           let first = !p = 0 || t.[!p - 1] = '\n' in
           if name <> (if first then "at the beginning" else "in the line") then raise (Differs "the beginning of a line");
           took "the lexer" s (String.make 1 t.[!p]) (!p + 1)
       with Unix.Unix_error (Unix.EAGAIN, _, _) -> incr refusals);
      if where () <> !at then raise (Differs "the location")
    done;
    let rec at_end () = match C.input_line c with
      | _ -> "something after the end"
      | exception End_of_file -> "as the model"
      | exception Unix.Unix_error _ -> at_end () in
    at_end ()
  with Differs s -> s ^ " differs"

let () =
  let h = Hashtbl.create 5 in
  for _ = 1 to 100 do
    let r = guard run in
    Hashtbl.replace h r (1 + try Hashtbl.find h r with Not_found -> 0)
  done;
  (* The buffer does not grow with the text: the reader is asked for no more
     than the buffer holds. *)
  let left = ref 100_000 and most = ref 0 in
  let c = C.of_fun (fun b o l -> most := max !most l; let n = min l !left in Bytes.fill b o n 'a'; left := !left - n; n) (fun _ _ l -> l) in
  let n = ref 0 in
  (try while true do ignore (C.input_char c); incr n done with End_of_file -> ());
  line "a long text, input_char" (string_of_int !n) (Printf.sprintf "at most %d asked for" !most);
  line "100 random texts" "" (String.concat ", " (List.sort compare (Hashtbl.fold (fun r n l -> Printf.sprintf "%d %s" n r :: l) h [])));
  line "more than 1000 refusals" "" (string_of_bool (!refusals > 1000))
