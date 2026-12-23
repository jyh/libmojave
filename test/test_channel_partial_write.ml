(* Lm_channel's writes when the system takes a part of a request and then
   refuses the rest (2026-12-22), as a full disk does. The test runs itself
   again under "ulimit -f 1", so that a file may have one block (512 or 1024
   bytes, by the shell); 3000 bytes are output, and each flush is tried
   again after the file has been emptied. All the pieces together have to be
   the output, each byte once, and tell has to say where the next byte
   goes. The same for Lm_channel.write, which returns how much it wrote.
   First one write of 200000 bytes without the limit: the system is asked for
   64 KB at a time. An alarm ends the test after 30 s. Not on Windows (no
   file size limit). *)
open Pin
module C = Lm_channel

let all = String.init 3000 (fun i -> Char.chr (33 + (i * 7 + i / 90) mod 90))

(* What the file holds; then empty it. *)
let take fd =
  let n = (Unix.fstat fd).Unix.st_size in
  let b = Bytes.create n in
  ignore (Unix.lseek fd 0 Unix.SEEK_SET);
  let rec go off = if off < n then match Unix.read fd b off (n - off) with 0 -> () | k -> go (off + k) in go 0;
  Unix.ftruncate fd 0;
  ignore (Unix.lseek fd 0 Unix.SEEK_SET);
  Bytes.to_string b

let file () =
  let name = Filename.temp_file "partial" ".out" in
  let fd = Unix.openfile name [ Unix.O_RDWR; Unix.O_TRUNC ] 0o600 in
  Unix.unlink name;
  fd, C.create "c" C.FileChannel C.OutChannel true (Some fd)

let large () =
  let fd, c = file () in
  let s = String.init 200_000 (fun i -> Char.chr (33 + (i * 7 + i / 90) mod 90)) in
  let n = C.write c (Bytes.of_string s) 0 200_000 in
  line "write 200000 bytes, no limit" "" (Printf.sprintf "%d; the file is the output: %b" n (take fd = s));
  C.close c

let child () =
  ignore (Unix.alarm 30);
  Sys.set_signal Sys.sigxfsz Sys.Signal_ignore;
  let fd, c = file () in
  C.output_string c all;
  let pieces = Buffer.create 3000 and refused = ref 0 and tells = ref true in
  let rec flush k =
    let over = match C.flush c with () -> true | exception Unix.Unix_error _ -> incr refused; false in
    let size = (Unix.fstat fd).Unix.st_size in
    (* what is in the file and what waits: all of the output that is not in an earlier piece *)
    if C.tell c <> String.length all - Buffer.length pieces then tells := false;
    if size > 1024 then failwith "no file size limit";
    Buffer.add_string pieces (take fd);
    if not over && k > 0 then flush (k - 1) in
  flush 10;
  line "output 3000 bytes, flush until it is done, the file one block long" ""
    (Printf.sprintf "refused at least twice: %b; the pieces are the output: %b; tell right each time: %b"
       (!refused >= 2) (Buffer.contents pieces = all) !tells);
  let rec write k off pieces =
    if off = String.length all || k = 0 then List.rev pieces
    else match C.write c (Bytes.of_string all) off (String.length all - off) with
      | n -> let p = take fd in write (k - 1) (off + n) ((n = String.length p, p) :: pieces)
      | exception Unix.Unix_error _ -> List.rev ((false, take fd) :: pieces) in
  let pieces = write 10 0 [] in
  line "write the same in as many calls as it takes" ""
    (Printf.sprintf "each returned what the file got: %b; the pieces are the output: %b"
       (List.for_all fst pieces) (String.concat "" (List.map snd pieces) = all));
  C.close c;
  (* the file stays full: the error comes with the next write, under Unix.write's name *)
  let _, c = file () in
  let n = C.write c (Bytes.of_string all) 0 (String.length all) in
  line "write 3000 bytes, then write again to the full file" ""
    (Printf.sprintf "a part: %b, then %s" (n > 0 && n < String.length all)
       (match C.write c (Bytes.of_string all) n (String.length all - n) with
        | n -> string_of_int n
        | exception Unix.Unix_error (Unix.EFBIG, name, _) -> "EFBIG from " ^ name
        | exception e -> Printexc.to_string e));
  C.close c

let () =
  if Array.length Sys.argv > 1 then child ()
  else begin
    large ();
    match Unix.system (Printf.sprintf "ulimit -f 1 && exec %s child" (Filename.quote Sys.executable_name)) with
    | Unix.WEXITED 0 -> ()
    | Unix.WEXITED n -> Printf.printf "exit %d\n" n
    | Unix.WSIGNALED _ | Unix.WSTOPPED _ -> print_endline "killed"
  end
